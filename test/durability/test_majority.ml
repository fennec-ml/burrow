(* What a client of the server was told to be on the disk, when the power fails right after that. *)

open Hunt_unit

let d = Bson.doc
let i = Bson.int
let s = Bson.str

(* Nobody waits for the disk but who says so. The path of a socket has to be short. *)
let with_server dir f =
  let home = Filename.temp_dir "burrow" "" in
  Fun.protect ~finally:(fun () -> Children.remove home) @@ fun () ->
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and address = `Unix (Filename.concat home "s") in
  let server = Burrow_server.make ~sw (Burrow.Databases.at ~sw ~durability:Relaxed dir) in
  ignore (Burrow_server.listen server ~net address);
  f (Burrow_server.Client.connect ~sw ~net address);
  Burrow_server.finish server

let one n more = [ ("insert", s "c"); ("documents", Bson.array [ d [ ("_id", i n) ] ]) ] @ more
let session = d [ ("id", Bson.Binary { subtype = 4; data = String.make 16 'x' }) ]
let within n more = [ ("lsid", session); ("txnNumber", Bson.Int64 (Int64.of_int n)); ("autocommit", Bson.bool false) ] @ more
let rec is_failure = function
  | Burrow.Store.Disk_failed _ -> true
  | Eio.Exn.Multiple l -> List.for_all (fun (e, _) -> is_failure e) l
  | _ -> false

let concern w = [ ("writeConcern", d [ ("w", w) ]) ]

(* Somebody writes into b and does not wait. A transaction reads that, writes something into a by it, and waits. *)
let round client n =
  let ask db command = ignore (Burrow_server.Client.run client ~db command) in
  ask "b" (one n (concern (i 1)));
  ask "b" ([ ("find", s "c"); ("filter", d [ ("_id", i n) ]) ] @ within n [ ("startTransaction", Bson.bool true) ]);
  ask "a" (one n (within n []));
  ask "admin" ([ ("commitTransaction", i 1) ] @ within n (concern (s "majority")));
  Recorder.safe n

(* What there is before the disk is watched. *)
let begun =
  lazy
    (let dir = Children.directory "begun" in
     Recorder.forget ();
     Recorder.watch "";
     Recorder.run "before";
     with_server dir (fun client -> round client 0);
     Recorder.read_all dir)

let watched files =
  let dir = Children.directory "watched" in
  Recorder.write_all dir files;
  Recorder.forget ();
  Recorder.watch dir;
  Recorder.run "then";
  dir

let there dir name =
  let _, found = Whole.check (Filename.concat dir name) in
  List.filter_map (fun doc -> Bson.get_int doc "_id") (Option.value ~default:[] (List.assoc_opt "c" found))

let%test_unit "what a transaction has only read is safe with what it has made of that" =
  let files = Lazy.force begun in
  let dir = watched files and elsewhere = Children.directory "elsewhere" in
  with_server dir (fun client -> for n = 1 to 10 do round client n done);
  Recorder.watch "";
  let events = Recorder.events () in
  Order.check files events;
  Recorder.run "after";
  let look k (e : Recorder.event) =
    if e.what = Safe then begin
      Recorder.write_all elsewhere (Recorder.left_of `Worst files (Array.sub events 0 (k + 1)));
      check (Printf.sprintf "%d is in a" e.at) (List.mem e.at (there elsewhere "a"));
      check (Printf.sprintf "%d is in b, where it was read" e.at) (List.mem e.at (there elsewhere "b"))
    end
  in
  Array.iteri look events

let at path doc = List.fold_left (fun v name -> Option.bind v (fun v -> Bson.get v name)) (Some doc) path

(* One trip to the disk fails, whichever it is, or two in a row, and afterwards the system says that all is well. If the commit is refused then, it has not
   happened. If it is only not known whether it is safe, the client hears that, and hears it again if it asks once more. *)
let commit_while_one_fails files ~times time =
  let dir = watched files and elsewhere = Children.directory "elsewhere" in
  let outcome = ref `Refused in
  let both name = List.mem 1 (there elsewhere name) in
  let ask client =
    let ask db command = Burrow_server.Client.ask client ~db command in
    let commit () = ask "admin" ([ ("commitTransaction", i 1) ] @ within 1 (concern (s "majority"))) in
    let is_there name = at [ "cursor"; "firstBatch" ] (ask name [ ("find", s "c"); ("filter", d [ ("_id", i 1) ]) ]) <> Some (Bson.array []) in
    Recorder.fail_after time ~times;
    ignore (ask "a" (one 1 (within 1 [ ("startTransaction", Bson.bool true) ])));
    ignore (ask "b" (one 1 (within 1 [])));
    let answer = commit () in
    let what =
      match (Bson.get answer "ok", at [ "writeConcernError"; "code" ] answer) with
      | Some (Float 1.), None -> `Safe
      | Some (Float 1.), Some (Int 100) -> `There
      | _ -> `Refused
    in
    outcome := what;
    List.iter (fun name -> check (Printf.sprintf "it can be read in %s if it has happened" name) (is_there name = (what <> `Refused))) [ "a"; "b" ];
    if what = `There then check "the same again" (Bson.get answer "writeConcernError" = Bson.get (commit ()) "writeConcernError")
  in
  (try with_server dir ask with e when Recorder.(Array.exists (fun e -> e.what = Failed) (events ())) && is_failure e -> ());
  Recorder.watch "";
  let events = Recorder.events () in
  let look how =
    Recorder.write_all elsewhere (Recorder.left_of how files events);
    let a = both "a" and b = both "b" in
    check "in both, or in none" (a = b);
    match !outcome with `Safe -> check "it is safe" a | `Refused -> check "it never happens" (not a) | `There -> ()
  in
  Order.check files events;
  Recorder.run "after";
  List.iter (fun how -> Recorder.explained (fun () -> look how)) [ `Worst; `Any; `Any; `Any; `Best ];
  (!outcome, Array.exists (fun (e : Recorder.event) -> e.what = Failed) events)

let%test_unit "a disk that fails while a client waits for it" =
  Random.init 3;
  let files = Lazy.force begun in
  let rec go times time outcomes =
    match commit_while_one_fails files ~times time with outcome, true -> go times (time + 1) (outcome :: outcomes) | _, false -> outcomes
  in
  let outcomes = go 2 1 (go 1 1 []) in
  List.iter (fun it -> check "each of them has been there" (List.mem it outcomes)) [ `Safe; `There; `Refused ]

let () = exit (run ())
