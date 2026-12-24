include Hunt_unit

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let all = d []
let up = i 1
let down = i (-1)
let show_docs docs = String.concat "\n" (List.map Bson.to_string docs)
let dirs = ref 0

(* What is asked here of a few documents is asked to see what C makes of them. *)
let () = Reader.few := 0

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

(* a new directory, gone at the end *)
let directory () =
  incr dirs;
  let dir = Filename.concat (Filename.get_temp_dir_name ()) (Printf.sprintf "burrow-test-%d-%d" (Unix.getpid ()) !dirs) in
  if Sys.file_exists dir then remove dir;
  let me = Unix.getpid () in
  at_exit (fun () -> if Unix.getpid () = me && Sys.file_exists dir then remove dir);
  dir

let eio f = Eio_main.run (fun _ -> Eio.Switch.run f)

let using ?name ?query_limit ?log ?(dir = directory ()) ~sw f =
  let db = Engine.open_ ~sw ?name ~durability:No_sync ?query_limit dir in
  if log <> None then Engine.keep_log db log;
  Fun.protect ~finally:(fun () -> Engine.close db) (fun () -> f db)

let with_db ?name ?query_limit ?log ?dir f = eio (fun sw -> using ?name ?query_limit ?log ?dir ~sw f)
let with_docs ?log docs f = with_db ?log (fun db -> let c = Engine.collection db "t" in List.iter (fun x -> ignore (Engine.insert db c x)) docs; f db c)

(* OCaml has them in its List only since 5.3 *)
let take n l = List.filteri (fun k _ -> k < n) l
let drop n l = List.filteri (fun k _ -> k >= n) l

let name_of keys = String.concat "_" (List.map (fun (field, v) -> field ^ "_" ^ Bson.to_string v) keys)

let index ?(unique = false) ?(sparse = false) ?partial ?expire_after db c keys =
  let name = if partial = None then name_of keys else name_of keys ^ "_partial" and keys = d keys in
  Engine.ensure_index db c ~name ~keys ~unique ~sparse ?partial ?expire_after

let logged = Oplog.usual
let tail ?(after = 0) ?(most = max_int) db = match Engine.oplog_read db ~after most with Some (entries, _) -> entries | None -> fail "the log does not go back so far"
(* All that a cursor gives, so many at a time. One that goes in a circle would never end, and gives more than [most]. *)
let to_its_end ?tx ?(most = 10_000) ?(between = ignore) cursor size =
  let rec go n parts turn =
    if n > most then fail (Printf.sprintf "the cursor gave %d documents, and there are no more than %d" n most)
    else if Engine.at_end cursor then List.concat (List.rev parts)
    else begin
      let part = Engine.next ?tx cursor size in
      between turn;
      go (n + List.length part) (part :: parts) (turn + 1)
    end
  in
  go 0 [] 1

let refused n f = check_raises (Printf.sprintf "refused with %d" n) (function Refused.Refused (m, _) -> m = n | _ -> false) f
let ids docs = List.map (fun x -> Bson.to_string (Option.get (Bson.get x "_id"))) docs
let check_docs what expected got = check_eq what ~show:show_docs ~equal:(List.equal Bson.same) ~expected ~got
let check_ids what expected got = check_eq what ~show:(String.concat ",") ~expected ~got:(ids got)
let set fields = d [ ("$set", d fields) ]

(* what it gives, and how many entries and documents were read for it *)
let looking ask =
  let effort = Effort.make () in
  let found = ask effort in
  let sum f = List.fold_left (fun n look -> n + f look) 0 (Effort.looks effort) in
  (found, sum Effort.keys_of, sum (fun (look : Effort.look) -> look.documents))

(* what a query gives, by looking at each document *)
let expected ?vars ?sort ?limit docs q =
  let matches = Query.Matcher.matches (Query.Matcher.compile ?vars (d q)) in
  let sorted = Option.fold ~none:Fun.id ~some:(fun sort l -> Query.Sorter.sort_by (Query.Sorter.compile ?vars sort) Fun.id (List.to_seq l)) sort in
  let found = sorted (List.filter matches docs) in
  Option.fold ~none:found ~some:(fun most -> take most found) limit

(* ---- other processes ----------------------------------------------------------------------------------- *)

(* This program once more, which then does nothing but [child dir what]. It has a name, since all files here are one program. *)
let again name child =
  (match String.split_on_char ':' (Option.value (Sys.getenv_opt "BURROW_CHILD") ~default:"") with
   | [ its; dir; what ] when its = name -> child dir what; exit 0
   | _ -> ());
  fun ?(input = Unix.stdin) ?(output = Unix.stdout) dir what ->
    let env = Array.append (Unix.environment ()) [| Printf.sprintf "BURROW_CHILD=%s:%s:%s" name dir what |] in
    Unix.create_process_env Sys.executable_name [| Sys.executable_name |] env input output Unix.stderr

(* A busy machine can take a minute to start a program. Nobody waits longer than it takes, so this is only for what never comes. *)
let patience = 120.

let rec ended pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> ended pid

(* for one that may never end *)
let ended_in_time pid =
  let limit = Unix.gettimeofday () +. patience in
  let rec look () =
    match Unix.waitpid [ WNOHANG ] pid with
    | 0, _ when Unix.gettimeofday () > limit -> Unix.kill pid Sys.sigkill; ignore (ended pid); fail "it does not end"
    | 0, _ | (exception Unix.Unix_error (EINTR, _, _)) -> Unix.sleepf 0.002; look ()
    | _, status -> status
  in
  look ()
