module L = Burrow_lmdb

type durability = Full | No_meta_sync | No_sync

type t = {
  env : L.env;
  dir : string;
  durability : durability;
  idle : L.txn list Atomic.t; (* read transactions that wait to be used again *)
  kept : L.txn list Atomic.t; (* and those that go on until they are ended *)
}

type +'m txn = { raw : L.txn; mutable held : held list; mutable writes : int } constraint 'm = [< `R | `W ]
and held = { release : unit -> unit }
type db = L.dbi

exception Full_disk

let guarded f x =
  try f x with
  | L.Error (n, _) when n = L.map_full -> raise Full_disk
  | L.Error (28, _) (* ENOSPC, on Linux and macOS *) -> raise Full_disk

let rec directory dir =
  if not (Sys.file_exists dir) then begin
    ignore (directory (Filename.dirname dir));
    try Unix.mkdir dir 0o700 with Unix.Unix_error (EEXIST, _, _) -> ()
  end;
  Unix.realpath dir

(* LMDB's locks are lost if a process opens a file twice *)
let opened : (string, unit) Hashtbl.t = Hashtbl.create 8
let opening = Mutex.create ()

let open_ ?(map_size = 1 lsl 40) ?(max_dbs = 4096) ?(durability = Full) dir =
  let dir = directory dir in
  let sync = match durability with Full -> 0 | No_meta_sync -> L.no_meta_sync | No_sync -> L.no_sync in
  Mutex.protect opening (fun () ->
      if Hashtbl.mem opened dir then invalid_arg (dir ^ " is open in this process already");
      let env = L.env_open dir ~flags:(sync lor L.no_tls) ~map_size:(Int64.of_int map_size) ~max_dbs ~max_readers:1024 in
      Hashtbl.replace opened dir ();
      { env; dir; durability; idle = Atomic.make []; kept = Atomic.make [] })

let rec take_all idle = let l = Atomic.get idle in if Atomic.compare_and_set idle l [] then l else take_all idle

let close t =
  List.iter L.txn_abort (take_all t.kept @ take_all t.idle);
  Mutex.protect opening (fun () -> L.env_close t.env; Hashtbl.remove opened t.dir)

(* what every commit has waited for needs nothing more *)
let sync t = if t.durability <> Full then Eio_unix.run_in_systhread (fun () -> guarded L.env_sync t.env)

let backup t ~dir ~compact =
  (try Unix.mkdir dir 0o700 with Unix.Unix_error (EEXIST, _, _) -> ());
  Eio_unix.run_in_systhread (fun () -> guarded (fun () -> L.env_copy t.env dir ~compact) ())

type usage = { used_bytes : int64; map_bytes : int64 }

let usage t = let used_bytes, map_bytes = L.env_usage t.env in { used_bytes; map_bytes }

(* ---- transactions ---------------------------------------------------------------- *)

let rec pop idle =
  match Atomic.get idle with
  | [] -> None
  | txn :: rest as l -> if Atomic.compare_and_set idle l rest then Some txn else pop idle

let rec push idle txn = let l = Atomic.get idle in if not (Atomic.compare_and_set idle l (txn :: l)) then push idle txn

let reading t =
  match pop t.idle with
  | None -> L.txn_begin t.env ~read_only:true
  | Some txn -> ( match L.txn_renew txn with () -> txn | exception e -> L.txn_abort txn; raise e)

let fresh raw = { raw; held = []; writes = 0 }

(* a child may write, and what was held lies elsewhere then *)
let let_go txn = List.iter (fun h -> h.release ()) txn.held; txn.held <- []
let recycle t txn = let_go txn; L.txn_reset txn.raw; push t.idle txn.raw

let read t f =
  let txn = fresh (reading t) in
  match f txn with x -> recycle t txn; x | exception e -> recycle t txn; raise e

let begin_read t = let txn = fresh (reading t) in push t.kept txn.raw; txn

let rec remove kept txn =
  let l = Atomic.get kept in
  List.memq txn l && (Atomic.compare_and_set kept l (List.filter (fun other -> other != txn) l) || remove kept txn)

(* one that [close] has ended is not there any more *)
let end_read t txn = if remove t.kept txn.raw then recycle t txn

let id txn = L.txn_id txn.raw
let writes txn = txn.writes
let begin_write t = fresh (L.txn_begin t.env ~read_only:false)
let child txn = let_go txn; fresh (L.txn_begin_child txn.raw)

let commit_child txn ~into =
  let_go txn;
  guarded L.txn_commit txn.raw;
  into.writes <- into.writes + txn.writes

let abort txn = let_go txn; L.txn_abort txn.raw

let commit t txn =
  let_go txn;
  if t.durability = No_sync then guarded L.txn_commit txn.raw
  else Eio_unix.run_in_systhread (fun () -> guarded L.txn_commit_blocking txn.raw)

(* ---- tables ------------------------------------------------------------------------- *)

let existing txn name = L.dbi_open txn.raw name ~create:false
let db txn name = Option.get (guarded (fun () -> L.dbi_open txn.raw name ~create:true) ())
let entries txn db = L.entries txn.raw db
let bytes txn db = L.bytes txn.raw db
let get txn db key = L.get txn.raw db key
let find txn db key = Raw.find txn.raw db key
let writing txn f x = txn.writes <- txn.writes + 1; guarded f x
let put txn db key data = writing txn (L.put txn.raw db key) data
let add txn db key data = writing txn (L.add txn.raw db key) data || (txn.writes <- txn.writes - 1; false)
let del txn db key = writing txn (L.del txn.raw db) key || (txn.writes <- txn.writes - 1; false)
let clear txn db = writing txn (L.clear txn.raw) db

type range = Scan.range = { lo : string; hi : string option }

let everything = { lo = ""; hi = None }

(* LMDB has no empty key *)

let hold txn release =
  let held = { release } in
  txn.held <- held :: txn.held;
  fun () ->
    if List.memq held txn.held then begin
      txn.held <- List.filter (fun h -> h != held) txn.held;
      release ()
    end

let estimate txn db range = Scan.estimate txn.raw db range

let scan txn ~records ?(how = { Scan.once = false; each = 0; whole = max_int }) ?(at_once = 256) parts =
  let scan = Scan.open_ txn.raw ~records how ~at_once parts in
  (scan, hold txn (fun () -> Scan.close scan))

let nearest txn ~records ~at_once way centre =
  let near = Near.open_ txn.raw ~records way centre ~at_once in
  (near, hold txn (fun () -> Near.close near))

let walk txn db ?at_once ?(rev = false) range =
  scan txn ~records:db ?at_once [ { backwards = rev; runs = [ { table = db; index = false; prefix = 0; ranges = [ range ]; values = [] } ]; certain = true } ]

let first ?(rev = false) txn db =
  let scan, close = walk txn db ~at_once:1 ~rev everything in
  let rec go () = if Scan.at_end scan then None else match Scan.next scan None ~most:1 with raw :: _ -> Some raw | [] -> go () in
  let found = go () in
  close ();
  found

(* copied before the caller can write, which would move them; first a few, for often one is enough *)
let entries_of txn db ?(rev = false) ?(most = max_int) range =
  let at_once = 64 in
  let rec go (scan, close) left next () =
    if left = 0 || Scan.at_end scan then (close (); Seq.Nil)
    else
      let found = List.map (fun raw -> (Raw.key raw, Raw.document raw)) (Scan.next scan None ~most:(min left next)) in
      Seq.append (List.to_seq found) (go (scan, close) (left - List.length found) (min at_once (2 * next))) ()
  in
  fun () -> go (walk txn db ~at_once ~rev range) most 1 ()
