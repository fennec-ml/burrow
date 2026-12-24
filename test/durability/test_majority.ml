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
let concern w = [ ("writeConcern", d [ ("w", w) ]) ]

(* Somebody writes into b and does not wait. A transaction reads that, writes something into a by it, and waits. *)
let round client n =
  let ask db command = ignore (Burrow_server.Client.run client ~db command) in
  ask "b" (one n (concern (i 1)));
  ask "b" ([ ("find", s "c"); ("filter", d [ ("_id", i n) ]) ] @ within n [ ("startTransaction", Bson.bool true) ]);
  ask "a" (one n (within n []));
  ask "admin" ([ ("commitTransaction", i 1) ] @ within n (concern (s "majority")));
  Recorder.safe n

let there dir name =
  let _, found = Whole.check (Filename.concat dir name) in
  List.filter_map (fun doc -> Bson.get_int doc "_id") (Option.value ~default:[] (List.assoc_opt "c" found))

let%test_unit "what a transaction has only read is safe with what it has made of that" =
  let begun = Children.directory "begun" and dir = Children.directory "watched" and elsewhere = Children.directory "elsewhere" in
  Recorder.forget ();
  Recorder.watch "";
  Recorder.run "before";
  with_server begun (fun client -> round client 0);
  let files = Recorder.read_all begun in
  Recorder.write_all dir files;
  Recorder.forget ();
  Recorder.watch dir;
  Recorder.run "then";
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

let () = exit (run ())
