(* Transactions of clients over several databases. What a mongod says to each statement is in ../conformance/transactions.txt. *)

open Support

let insert id = [ ("insert", s "c"); ("documents", l [ d [ ("_id", i id); ("n", i 0) ] ]) ]
let add ?(id = 1) n = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$inc", d [ ("n", i n) ]) ]) ] ]) ]
let find = [ ("find", s "c"); ("sort", d [ ("_id", i 1) ]) ]
let ok answer = get "ok" answer = Float 1. && get "writeErrors" answer = Null
let numbers answer = List.filter_map (fun doc -> Bson.get_int doc "n") (batch answer)
let run (server : server) = let client = server.connect () in fun db command -> Client.ask client ~db command
let shows what expected got = check_eq what ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected ~got
let twice f = f ?log:None (); f ?log:(Some { Burrow.Oplog.usual with seconds = 1e6 }) ()

let%test_unit "each is as it was at the first statement, whoever has asked for it until then" =
  twice (fun ?log () ->
      let dir = directory () in
      with_server ~dir ?log (fun server -> List.iter (fun db -> ignore (run server db (insert 1))) [ "a"; "b"; "c"; "d"; "f" ]);
      with_server ~dir ?log (fun server ->
          let a = run server and b = run server and x = session () in
          ignore (b "b" find);
          shows "begins" [ 0 ] (numbers (a "a" (find @ first x 1)));
          (* the first two were open, the third is opened by another client, the fourth by nobody, there was no fifth one, and one goes *)
          List.iter (fun db -> check db (ok (b db (add 1)) && ok (b db (insert 2)))) [ "a"; "b"; "c" ];
          check "a new one" (ok (b "e" (insert 1)));
          check "one is dropped" (ok (b "f" [ ("dropDatabase", i 1) ]));
          List.iter (fun db -> shows db [ 0 ] (numbers (a db (find @ next x 1)))) [ "a"; "b"; "c"; "d"; "f" ];
          shows "nothing was in the new one" [] (numbers (a "e" (find @ next x 1)));
          check "and others can be made" (ok (a "g" (insert 7 @ next x 1)) && ok (a "d" (add 5 @ next x 1)) && ok (a "admin" (commit @ next x 1)));
          let after = [ ("a", [ 1; 0 ]); ("b", [ 1; 0 ]); ("c", [ 1; 0 ]); ("d", [ 5 ]); ("e", [ 0 ]); ("f", []); ("g", [ 0 ]) ] in
          List.iter (fun (db, all) -> shows (db ^ " afterwards") all (numbers (b db find))) after))

let%test_unit "what is only read is not made" =
  with_server (fun server ->
      let a = run server and x = session () in
      check "there is one" (ok (a "a" (insert 1)));
      shows "nothing" [] (numbers (a "none" (find @ first x 1)));
      check "and something elsewhere" (ok (a "a" (add 1 @ next x 1)) && ok (a "admin" (commit @ next x 1)));
      check "no database of that name" (not (List.mem_assoc "none" (Burrow.Databases.all server.databases))))

let%test_unit "of many databases only some are kept for it, and those that were used together are among them" =
  twice (fun ?log () ->
      with_server ?log (fun server ->
          let a = run server and b = run server and x = session () in
          let all = List.init 40 (Printf.sprintf "many%02d") in
          List.iter (fun db -> ignore (b db (insert 1))) all;
          let one = List.nth all 7 and other = List.nth all 33 in
          let both number ?(meanwhile = ignore) other =
            shows "the first one" [ 0 ] (numbers (a one (find @ first x number)));
            meanwhile ();
            a other (find @ next x number)
          in
          let changed () = check "changed" (ok (b other (add 1))) in
          if log <> None then shows "nothing has changed there, as its log says" [ 0 ] (numbers (both 1 (List.nth all 20)));
          let gone = both 2 ~meanwhile:changed other in
          is "it is not known what was there" "code" (i 246) gone;
          is "and the driver begins anew" "errorLabels" transient gone;
          shows "now it is" [ 1 ] (numbers (both 3 ~meanwhile:changed other))))

let%test_unit "clients that move something from one to another, while collections move, and others count" =
  with_server ~replica_set:(Burrow_server.replica_set "rs") (fun server ->
      let dbs = [ "a"; "b"; "c" ] and accounts = 4 and movers = 6 and each = 25 in
      let b = run server in
      List.iter (fun db -> List.iter (fun id -> ignore (b db (insert id))) (List.init accounts Fun.id)) dbs;
      List.iter (fun name -> ignore (b "a" [ ("create", s name) ])) [ "x"; "y" ];
      let left = ref movers in
      let rec again f = if not (f ()) then begin Eio_unix.sleep 0.001; again f end in
      let mover k () =
        let mine = run server and x = session () and random = Random.State.make [| k |] and number = ref 0 in
        let pick of_ = List.nth of_ (Random.State.int random (List.length of_)) in
        for _ = 1 to each do
          let from = pick dbs in
          let into = pick (List.filter (( <> ) from) dbs) and amount = 1 + Random.State.int random 9 in
          let move db amount by = ok (mine db (add amount ~id:(Random.State.int random accounts) @ by x !number)) in
          again (fun () -> incr number; move from (-amount) first && move into amount next && ok (mine "admin" (commit @ next x !number)))
        done;
        decr left
      in
      let counter () =
        let mine = run server and x = session () and number = ref 0 in
        while !left > 0 do
          incr number;
          let count k db = List.fold_left ( + ) 0 (numbers (mine db (find @ (if k = 0 then first else next) x !number))) in
          shows "nothing is under way" [ 0 ] [ List.fold_left ( + ) 0 (List.mapi count dbs) ];
          ignore (mine "admin" (commit @ next x !number))
        done
      in
      (* in opposite ways *)
      let renames name () =
        let mine = run server and there = ref (List.hd dbs) in
        while !left > 0 do
          let into = List.find (( <> ) !there) (if name = "x" then dbs else List.rev dbs) in
          check "it moves" (ok (mine "admin" [ ("renameCollection", s (!there ^ "." ^ name)); ("to", s (into ^ "." ^ name)) ]));
          there := into
        done
      in
      Eio.Fiber.all (counter :: renames "x" :: renames "y" :: List.init movers mover);
      shows "all is there" [ 0 ] [ List.fold_left (fun n db -> n + List.fold_left ( + ) 0 (numbers (b db find))) 0 dbs ])
