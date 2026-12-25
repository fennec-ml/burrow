module L = Burrow_lmdb

type durability = Url.durability = Full | Relaxed | No_sync

type t = {
  env : L.env;
  dir : string;
  durability : durability;
  idle : L.txn list Atomic.t; (* read transactions that wait to be used again *)
  kept : L.txn list Atomic.t; (* and those that go on until they are ended *)
  saved : int Atomic.t; (* the last transaction that somebody waited for, and that is on the disk *)
  saving : unit Eio.Promise.t option Atomic.t; (* while somebody does *)
  inside : int Atomic.t; (* all transactions that read, those that wait as well, and who uses the file otherwise *)
  closing : bool Atomic.t;
  forks : int; (* how often this process had been forked when it was opened *)
}

exception Closed

type db = L.dbi

(* The range that was estimated last, and the way into it. Whoever reads it goes on from there. A write can move what is on the way. *)
type begun = { way : Scan.way; mutable table : db; mutable range : Scan.range }

type +'m txn = {
  raw : L.txn;
  store : t;
  is_draft : bool;
  mutable held : held list;
  users : int Atomic.t; (* so many are in the middle of doing something in it, for they may have to wait, and go on then; or see [end_read] *)
  mutable busy : int; (* so many of them have asked for something, or -1 if somebody is writing *)
  mutable writes : int;
  mutable spoilt : exn option; (* see [spoil] *)
  mutable over : bool;
  mutable begun : begun option;
}
  constraint 'm = [< `R | `W ]
and held = { release : unit -> unit }

exception Full_disk
exception Disk_failed of string
exception Damaged = L.Damaged
exception Other_format of string

let () =
  Printexc.register_printer (function
    | Closed -> Some "the database is closed: the switch that it was opened with is over, Engine.close was called, or this process was forked since then"
    | Full_disk -> Some "the disk is full"
    | Damaged -> Some "the file of the database is damaged: a disk or another program has changed it"
    | Other_format why -> Some why
    | Disk_failed why -> Some why
    | _ -> None)

(* ENOSPC, and EDQUOT on macOS and on Linux *)
let no_room n = n = L.map_full || n = 28 || n = 69 || n = 122
let guarded f x = try f x with L.Error (n, _) when no_room n -> raise Full_disk

(* ENFILE and EMFILE: that has nothing to do with the disk, and passes *)
let no_file_to_open n = n = 23 || n = 24

(* what the system said once is said again to everybody who wants to write *)
let not_failed f x =
  try f x with L.Error (n, why) when n > 0 && not (no_file_to_open n) ->
    let so = "so nobody knows what it has of it, and nothing more is written until the database is opened anew" in
    raise (Disk_failed (Printf.sprintf "the disk did not take what was written (%s), %s" why so))

(* ENOENT and EINVAL: that is what the system says of a file in a directory that is just being removed *)
let no_directory n = n = 2 || n = 22

let unusable file why = raise (Sys_error (file ^ ": " ^ why))

let rec directory ?(sync = false) dir =
  if not (Sys.file_exists dir) then begin
    let parent = directory ~sync (Filename.dirname dir) in
    (try Unix.mkdir dir 0o700 with Unix.Unix_error (EEXIST, _, _) -> () | Unix.Unix_error (e, _, _) -> unusable dir (Unix.error_message e));
    if sync then L.sync_names parent
  end;
  match Unix.realpath dir with
  | dir -> dir
  | exception Unix.Unix_error (ENOENT, _, _) -> directory ~sync dir (* somebody has just removed it *)
  | exception Unix.Unix_error (e, _, _) -> unusable dir (Unix.error_message e)

(* at a time, of all processes together *)
let most_readers = 1024

(* A process that was forked has all that its parent had in its memory, but none of the threads and locks that belong to it, and the parent goes on with it. So
   what was open is closed there, nothing that was going on is ended, and it can be opened anew. *)
let is_of_parent t = t.forks <> Process.forks ()

(* LMDB's locks are lost if a process opens a file twice *)
let opened = Process.once (fun () -> (Mutex.create (), Hashtbl.create 8))
let with_opened f = let lock, opened = opened () in Mutex.protect lock (fun () -> f opened)

let open_ ?(map_size = 1 lsl 46) ?(max_dbs = 4096) ?(durability = Full) dir =
  let syncs = durability <> No_sync in
  let began = Unix.gettimeofday () in
  let rec open_env ?(tries = 0) dir =
    match L.env_open dir ~map_size ~max_dbs ~max_readers:most_readers ~syncs with
    | env -> env
    | exception L.Error (n, _) when (not (Sys.file_exists dir)) || (no_directory n && (tries < 100 || Unix.gettimeofday () -. began < 1.)) ->
      (* another process has just removed it, and it can be there again. For a file system that cannot do what we need this is a second lost. *)
      open_env ~tries:(tries + 1) (directory ~sync:syncs dir)
    | exception L.Error (n, _) when n = L.no_lmdb || n = L.other_lmdb -> raise (Other_format (Filename.concat dir "data.mdb" ^ " is no database of Burrow"))
    | exception L.Error (n, why) when n > 0 && not (no_file_to_open n) -> unusable dir why
  in
  let dir = directory ~sync:syncs dir in
  with_opened (fun opened ->
      if Hashtbl.mem opened dir then invalid_arg (dir ^ " is open in this process already");
      let env = open_env dir in
      Hashtbl.replace opened dir ();
      { env; dir; durability; idle = Atomic.make []; kept = Atomic.make []; saved = Atomic.make 0; saving = Atomic.make None;
        inside = Atomic.make 0; closing = Atomic.make false; forks = Process.forks () })

let refuse_format t what = raise (Other_format (t.dir ^ " " ^ what))

(* Only what is new asks whether there is a way in: a transaction that waits to be used again is counted already. *)
let enter t =
  if is_of_parent t then raise Closed;
  Atomic.incr t.inside;
  if Atomic.get t.closing then begin Atomic.decr t.inside; raise Closed end

let leave t = Atomic.decr t.inside
let within t f = enter t; Fun.protect ~finally:(fun () -> leave t) f

let rec take_all idle = let l = Atomic.get idle in if Atomic.compare_and_set idle l [] then l else take_all idle

(* Others can be in the middle of a read. They give their transactions back, and find none after that. *)
let rec wait_for_readers t =
  List.iter (fun raw -> L.abort raw; leave t) (take_all t.idle);
  if Atomic.get t.inside > List.length (Atomic.get t.kept) then begin Waiting.a_moment (); wait_for_readers t end

let ended t env_close =
  Atomic.set t.closing true;
  wait_for_readers t;
  let kept = take_all t.kept in
  List.iter L.abort (kept @ take_all t.idle);
  Fun.protect (fun () -> Waiting.aside (fun () -> not_failed env_close t.env))
    ~finally:(fun () -> with_opened (fun opened -> Hashtbl.remove opened t.dir))

let close t = if not (is_of_parent t) then ended t L.env_close
let destroy t ~next = ended t (L.env_destroy ~next)

(* One waits for the disk, for all that is written by then, and who comes meanwhile waits for the next time. *)
let rec save t id =
  if Atomic.get t.saved < id then
    match Atomic.get t.saving with
    | Some over -> Waiting.await over; save t id
    | None ->
      let over, set_over = Eio.Promise.create () in
      if Atomic.compare_and_set t.saving None (Some over) then
        Fun.protect ~finally:(fun () -> Atomic.set t.saving None; Eio.Promise.resolve set_over ()) (fun () ->
            let newest = L.newest t.env in
            Waiting.aside (fun () -> not_failed (L.wait t.env) newest);
            Atomic.set t.saved newest);
      save t id

let sync t = within t (fun () -> save t (L.newest t.env))
let confirm t id = if t.durability = Full then within t (fun () -> save t id)
let rec is_there t id = let saved = Atomic.get t.saved in if saved < id && not (Atomic.compare_and_set t.saved saved id) then is_there t id
let is_saved t id = t.durability <> Relaxed || Atomic.get t.saved >= id

let durability t = t.durability
let dir t = t.dir
let saving t = t.durability = Full && Atomic.get t.saving <> None

let newest t = within t (fun () -> L.newest t.env)
let is_coming t = within t (fun () -> L.coming t.env)
let bell t = within t (fun () -> guarded L.bell t.env)
let listen t = within t (fun () -> L.listen t.env)
let ring t = try within t (fun () -> L.ring t.env) with Closed -> ()
let give_time t : Clock.time = L.give_time t.env
let settle t (time : Clock.time) = within t (fun () -> L.settle t.env time)

let backup t ~dir ~compact =
  let dir = directory ~sync:true dir in
  if Sys.file_exists (Filename.concat dir "data.mdb") then raise (Sys_error (dir ^ ": there is a database already"));
  within t (fun () ->
      Waiting.aside (fun () -> guarded (fun () -> L.env_copy t.env dir ~compact; L.sync_names (Filename.dirname dir)) ());
      (* who goes on from the copy with the log must not have what a power failure takes away here *)
      if t.durability <> No_sync then save t (L.newest t.env))

(* ---- transactions ---------------------------------------------------------------- *)

let rec pop idle =
  match Atomic.get idle with
  | [] -> None
  | txn :: rest as l -> if Atomic.compare_and_set idle l rest then Some txn else pop idle

let rec push idle txn = let l = Atomic.get idle in if not (Atomic.compare_and_set idle l (txn :: l)) then push idle txn

let reading t =
  if is_of_parent t then raise Closed;
  match pop t.idle with
  | None -> enter t; ( match L.read t.env with txn -> txn | exception e -> leave t; raise e)
  | Some txn -> ( match L.renew t.env txn with () -> txn | exception e -> L.abort txn; leave t; raise e)

(* Most places are needed for a moment only, and are soon free for another one. *)
let patience = 30.

let rec with_a_place ?(until = infinity) f x =
  match f x with
  | v -> v
  | exception L.Error (n, _) when n = L.readers_full ->
    let now = Unix.gettimeofday () in
    if now > until then Query.Refused.refuse 365 "there are %d transactions that read in this database, and there is no room for more" most_readers;
    Query.Pace.now ();
    Waiting.a_moment ();
    with_a_place ~until:(Float.min until (now +. patience)) f x

let fresh ?(is_draft = false) store raw =
  { raw; store; is_draft; held = []; users = Atomic.make 0; busy = 0; writes = 0; spoilt = None; over = false; begun = None }

let forget_way txn = if Option.is_some txn.begun then txn.begun <- None

(* a child may write, and what was held lies elsewhere then *)
let let_go txn = List.iter (fun h -> h.release ()) txn.held; txn.held <- []
let end_ txn = let_go txn; forget_way txn; txn.over <- true

let used txn step f =
  Atomic.incr txn.users;
  txn.busy <- txn.busy + step;
  let leave () = txn.busy <- txn.busy - step; if Atomic.fetch_and_add txn.users (-1) = 1 then let_go txn in
  match f () with x -> leave (); x | exception e -> leave (); raise e

let using txn f = used txn 0 f

(* What is read lies in the pages, and these move when somebody writes. *)
let is_busy () = invalid_arg "Engine: a transaction is for one at a time, and somebody is in the middle of something in this one"
let check_alone txn = if txn.busy <> 0 then is_busy ()
let ask txn f = if txn.busy < 0 then is_busy () else used txn 1 f
let change txn f = check_alone txn; used txn (-1) f
let aside txn f = if txn.busy >= 0 then f () else begin txn.busy <- 1; Fun.protect f ~finally:(fun () -> txn.busy <- -1) end
let in_turn txn f = let busy = txn.busy in txn.busy <- 0; Fun.protect f ~finally:(fun () -> txn.busy <- busy)
let is_used txn = Atomic.get txn.users > 0
let is_over txn = txn.over

(* each takes some 50 KB and a place *)
let most_idle = 64

let recycle t txn =
  end_ txn;
  if is_of_parent t then ()
  else if List.compare_length_with (Atomic.get t.idle) most_idle < 0 then begin L.reset txn.raw; push t.idle txn.raw end
  else begin L.abort txn.raw; leave t end

let give_up_tables (txn : [ `R ] txn) = end_ txn; L.reset txn.raw

let read t f =
  let txn = fresh t (with_a_place reading t) in
  match f txn with x -> recycle t txn; x | exception e -> recycle t txn; raise e

let held = Raw.held

type usage = { used_bytes : int64; free_bytes : int64; map_bytes : int64; disk_bytes : int64; disk_free_bytes : int64 }

let usage t =
  read t (fun txn ->
      let used_bytes, map_bytes, disk_bytes, disk_free_bytes = L.env_usage t.env in
      { used_bytes; free_bytes = Int64.of_int (L.free_bytes txn.raw); map_bytes; disk_bytes; disk_free_bytes })

let begin_read ?(wait = true) t = let txn = fresh t (if wait then with_a_place reading t else reading t) in push t.kept txn.raw; txn

(* Many can be in the middle of a question in the same state, also in several domains. What each has opened is its own, and the state is given back after the
   last of them. Once it is to be, their number n is there as -1 - n, and nobody comes to them. *)
let rec change_users txn f = let n = Atomic.get txn.users in let after = f n in if Atomic.compare_and_set txn.users n after then after else change_users txn f
let one_more n = if n < 0 then invalid_arg "Store: this state was given back" else n + 1
let one_less n = if n < 0 then n + 1 else n - 1

let go_on t txn f =
  within t (fun () ->
      ignore (change_users txn one_more : int);
      let own = { txn with held = []; users = Atomic.make 0 } in
      let leave () = let_go own; if change_users txn one_less = -1 then recycle t txn in
      match f own with x -> leave (); x | exception e -> leave (); raise e)

let stay t = enter t; let left = Atomic.make false in fun () -> if not (Atomic.exchange left true) then leave t

let rec take_one kept txn =
  let l = Atomic.get kept in
  List.memq txn l && (Atomic.compare_and_set kept l (List.filter (fun other -> other != txn) l) || take_one kept txn)

(* one that [close] has ended is not there any more *)
let end_read t txn = if take_one t.kept txn.raw then begin txn.over <- true; if change_users txn (fun n -> -1 - n) = -1 then recycle t txn end

let id txn = L.id txn.raw
let writes txn = txn.writes
let spoil txn e = if Option.is_none txn.spoilt then txn.spoilt <- Some e
let check_whole txn = Option.iter raise txn.spoilt

(* the first one of a process needs a place, too: it reads what is on the disk already *)
let the_writer t = match not_failed L.write t.env with Some raw -> raw | None -> Waiting.aside (fun () -> not_failed L.write_waiting t.env)

let begin_write t =
  if Atomic.get t.closing || is_of_parent t then raise Closed;
  fresh t (with_a_place the_writer t)

let draft t (at : [ `R ] txn) = within t (fun () -> fresh ~is_draft:true t (L.draft t.env at.raw))
let drafted txn = if txn.is_draft then L.drafted txn.raw else 0

(* Whatever writes in a transaction goes through here. A draft has nothing to do with the disk. *)
let guarded_in txn f x =
  forget_way txn;
  if not txn.is_draft then guarded f x
  else
    try f x with L.Error (n, _) when n = L.map_full || n = L.transaction_full ->
      Query.Refused.refuse 388 "transaction is too large and will not fit in the storage engine cache"

let child txn = let_go txn; fresh ~is_draft:txn.is_draft txn.store (L.child txn.raw)

let commit_child txn ~into =
  end_ txn;
  forget_way into;
  guarded_in txn L.commit_child txn.raw;
  into.writes <- into.writes + txn.writes

let abort txn = if not txn.over then begin end_ txn; if not (is_of_parent txn.store) then L.abort txn.raw end

(* a large one is some time in copying its pages *)
let commit txn =
  if is_of_parent txn.store then raise Closed;
  end_ txn;
  (* a draft is refused here, and the disk has no part in that *)
  let commit () = if txn.is_draft then L.commit txn.raw else not_failed (guarded L.commit) txn.raw in
  if txn.writes > 1000 then Waiting.aside commit else commit ()

(* Nothing is left to be written then. *)
let decide all =
  let ready (t, txn) = if is_of_parent t then raise Closed; end_ txn; txn.writes <- 0; txn.raw in
  let all_ready = Array.of_list (List.map ready all) in
  Waiting.aside (fun () -> not_failed (guarded (L.prepare all_ready)) (Query.Id.object_id ()))

let write t f =
  let txn = begin_write t in
  match f txn with x -> ignore (commit txn); x | exception e -> abort txn; raise e

(* ---- tables ------------------------------------------------------------------------- *)

(* LMDB makes room for so many when it opens the file *)
let table txn name ~create =
  try guarded_in txn (fun () -> L.dbi_open txn.raw name ~create) ()
  with L.Error (n, _) when n = L.tables_full -> Query.Refused.refuse 264 "there is no room for another collection or index in this database (max_dbs)"

let existing txn name = table txn name ~create:false
let share_tables txn = L.share txn.raw
let knows_tables txn = L.knows_all txn.raw
let db txn name = Option.get (table txn name ~create:true)
let entries txn db = L.entries txn.raw db
let bytes txn db = L.bytes txn.raw db

let some txn db n =
  let draw () = L.by_chance txn.raw db (int_of_float (Query.Id.random () *. 0x1p53)) in
  let known = Hashtbl.create (2 * n) and found = ref [] in
  (* The first ones say how full pages are. Whatever lies in fuller ones is found less often, and of the others some are left for that. *)
  let first = List.filter_map (fun _ -> draw ()) (List.init (64 + (2 * n)) Fun.id) in
  let most = float_of_int (List.fold_left (fun most (_, among) -> Int.max most among) 1 first) in
  let take (key, among) =
    if Hashtbl.length known < n && (not (Hashtbl.mem known key)) && Query.Id.random () *. most < float_of_int among then begin
      Hashtbl.add known key ();
      found := key :: !found
    end
  in
  List.iter take first;
  let rec go left = if Hashtbl.length known < n && left > 0 then begin Option.iter take (draw ()); go (left - 1) end in
  go (1000 * n);
  if Hashtbl.length known < n then None else Some !found
let get txn db key = L.get txn.raw db key
let find txn db key = Raw.find txn.raw db key
let writing txn f x = txn.writes <- txn.writes + 1; guarded_in txn f x
let put txn db key data = writing txn (L.put txn.raw db key) data
let add txn db key data = writing txn (L.add txn.raw db key) data || (txn.writes <- txn.writes - 1; false)
let del txn db key = writing txn (L.del txn.raw db) key || (txn.writes <- txn.writes - 1; false)
let fill txn db filling ~unique = writing txn (fun unique -> Filling.put filling txn.raw db ~unique) unique
let put_aside t filling = Waiting.aside (fun () -> guarded (fun dir -> Filling.put_aside filling ~dir) t.dir)

(* a little is sooner done than another thread is there *)
let aside_if_large filling work = if Filling.bytes filling < 1 lsl 20 then work () else Waiting.aside work
let arrange t filling = aside_if_large filling (fun () -> guarded (fun dir -> Filling.arrange filling ~dir) t.dir)
let put_down txn db filling = aside_if_large filling (fun () -> guarded_in txn (Filling.put_down filling txn.raw) db)

let clear txn db = writing txn (L.clear txn.raw) db

let notes txn db = Blocks.notes txn.raw db
let asking txn db ~fields = Blocks.asking txn.raw db ~fields
let pack txn db blocks ~most = writing txn (fun most -> Blocks.pack blocks txn.raw db ~most) most
let gather txn blocks ~documents from = Blocks.gather blocks txn.raw ~documents from
let put_blocks txn db blocks = writing txn (Blocks.put blocks txn.raw) db
let check_blocks txn db blocks ~documents from = Blocks.check blocks txn.raw db ~documents from
let columns txn ~index ~documents t numbers = Calculate.columns t txn.raw ~index ~documents numbers

let numbered n = let b = Bytes.create 8 in Bytes.set_int64_be b 0 (Int64.of_int n); Bytes.unsafe_to_string b
let number ?(at = 0) s = if String.length s < at + 8 then raise Damaged else Int64.to_int (String.get_int64_be s at)

type range = Scan.range = { lo : string; hi : string option }

let everything = { lo = ""; hi = None }

(* LMDB has no empty key *)

let hold txn release =
  let held = { release } in
  txn.held <- held :: txn.held;
  fun () ->
    match txn.held with
    | last :: others when last == held -> txn.held <- others; release ()
    | those when List.memq held those -> txn.held <- List.filter (fun h -> h != held) those; release ()
    | _ -> ()

let briefly txn f =
  let before = txn.held in
  txn.held <- [];
  let close () = if Atomic.get txn.users > 1 then txn.held <- List.rev_append txn.held before else begin let_go txn; txn.held <- before end in
  Fun.protect f ~finally:close

let estimate txn table range =
  let begun =
    match txn.begun with
    | Some begun -> begun.table <- table; begun.range <- range; begun
    | None -> let begun = { way = Scan.nowhere (); table; range } in txn.begun <- Some begun; begun
  in
  Scan.estimate txn.raw table range begun.way

let go_on_from_there txn scan = function
  | [ { Scan.runs = [ { table; ranges = [ (range, _) ]; turns = []; _ } ]; _ } ] -> (
    match txn.begun with Some begun when begun.table == table && begun.range == range -> Scan.go_on scan begun.way | _ -> ())
  | _ -> ()

let scan txn ~records ?(how = { Scan.once = Never; each = 0; nulls = 0; whole = max_int }) ?(at_once = 256) ?(ending = ignore) parts =
  let scan = Scan.open_ txn.raw ~records how ~at_once parts in
  go_on_from_there txn scan parts;
  (scan, hold txn (fun () -> ending scan; Scan.close scan))

let keyed txn ~records ?entries = Keyed.find txn.raw { records; entries }

let nearest txn ~records ~at_once ?(ending = ignore) way centre =
  let near = Near.open_ txn.raw ~records way centre ~at_once in
  (near, hold txn (fun () -> ending near; Near.close near))

let walk txn db ?at_once ?(rev = false) ?(certain = true) range =
  let run : Scan.run = { table = db; index = false; prefix = 0; ranges = [ (range, false) ]; values = []; inside = []; turns = [] } in
  scan txn ~records:db ?at_once [ { backwards = rev; runs = [ run ]; certain; key = None } ]

let between ~was ~now =
  Between.open_ ~was:((fst was).raw, snd was) ~now:((fst now).raw, snd now)

let first ?(rev = false) txn db =
  let scan, close = walk txn db ~at_once:1 ~rev everything in
  let rec go () = if Scan.at_end scan then None else match Scan.next scan None ~most:1 with raw :: _ -> Some raw | [] -> go () in
  let found = go () in
  close ();
  found

(* Copied before the caller can write, which would move them, and looked for again after that: of a transaction that has written
   very much LMDB gives pages back, and does not know who reads them. First a few, for often one is enough. *)
let entries_of txn db ?(rev = false) ?(most = max_int) range =
  let rec go range left at_once () =
    if left = 0 then Seq.Nil
    else begin
      let at_once = Int.min left at_once in
      let scan, close = walk txn db ~at_once ~rev range in
      let rec some () = if Scan.at_end scan then [] else match Scan.next scan None ~most:at_once with [] -> some () | found -> found in
      let found = List.map (fun raw -> (Raw.key raw, Raw.document raw)) (some ()) in
      close ();
      match found with
      | [] -> Seq.Nil
      | first :: _ ->
        let last, _ = List.fold_left (fun _ e -> e) first found in
        let range = if rev then { range with hi = Some last } else { range with lo = last ^ "\000" } in
        Seq.append (List.to_seq found) (go range (left - List.length found) (Int.min 64 (2 * at_once))) ()
    end
  in
  go range most 1
