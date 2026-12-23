module L = Burrow_lmdb

type durability = Full | No_meta_sync | No_sync

type t = {
  env : L.env;
  dir : string;
  durability : durability;
  idle : L.txn list Atomic.t; (* read transactions that wait to be used again *)
  kept : L.txn list Atomic.t; (* and those that go on until they are ended *)
}

type +'m txn = { raw : L.txn; mutable cursors : L.cursor list; mutable writes : int } constraint 'm = [< `R | `W ]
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

let fresh raw = { raw; cursors = []; writes = 0 }

(* LMDB wants no open cursor of a parent that has a child, and forgets them all at the end *)
let let_go txn = List.iter L.cursor_close txn.cursors; txn.cursors <- []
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
let writing txn f x = txn.writes <- txn.writes + 1; guarded f x
let put txn db key data = writing txn (L.put txn.raw db key) data
let add txn db key data = writing txn (L.add txn.raw db key) data || (txn.writes <- txn.writes - 1; false)
let del txn db key = writing txn (L.del txn.raw db) key || (txn.writes <- txn.writes - 1; false)
let clear txn db = writing txn (L.clear txn.raw) db

type range = { lo : string; hi : string option }

let everything = { lo = ""; hi = None }

(* LMDB has no empty key, neither to store nor to look for *)
let start lo = if lo = "" then "\000" else lo
let count txn db ?(most = max_int) { lo; hi } = L.count txn.raw db ~lo:(start lo) ~hi ~most

let scan txn db ?(rev = false) { lo; hi } =
  let inside key = if rev then String.compare key lo >= 0 else match hi with None -> true | Some hi -> String.compare key hi < 0 in
  fun () ->
    let cursor = L.cursor_open txn.raw db in
    txn.cursors <- cursor :: txn.cursors;
    let rec from found () =
      match found with
      | Some ((key, _) as entry) when inside key -> Seq.Cons (entry, fun () -> from (if rev then L.cursor_prev cursor else L.cursor_next cursor) ())
      | _ ->
        if List.memq cursor txn.cursors then begin
          txn.cursors <- List.filter (fun c -> c != cursor) txn.cursors;
          L.cursor_close cursor
        end;
        Seq.Nil
    in
    from (if rev then L.cursor_before cursor hi else L.cursor_from cursor (start lo)) ()
