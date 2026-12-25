(* Transactions of clients, and writes that a driver sends again because it has heard nothing of them. What a refusal says and
   does was asked of a mongod 8.3. *)

open Support

let insert ?(into = "c") docs = [ ("insert", s into); ("documents", l docs) ]
let find ?(from = "c") filter = [ ("find", s from); ("filter", d filter) ]
let set id fields = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$set", d fields) ]) ] ]) ]
let plus id = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$inc", d [ ("n", i 1) ]) ]) ] ]) ]

(* two connections of one client, and the program itself *)
let with_two f =
  with_server (fun server ->
      let a = server.connect () and b = server.connect () in
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "c" in
      List.iter (fun n -> ignore (Burrow.Engine.insert e c (d [ ("_id", i n); ("n", i 0) ]))) [ 1; 2; 3 ];
      let run client ?(db = "t") command = Client.ask client ~db command in
      f server (run a) (run b) (e, c))

let n_of (e, c) id = Option.bind (Burrow.Engine.find_one e c (d [ ("_id", i id) ])) (fun doc -> Bson.get_int doc "n")

let%test_unit "as a real mongod answers" = as_recorded "transactions"
let%test_unit "also in a replica set, where there is a log" = as_recorded ~replica_set:(Burrow_server.replica_set "rs") "transactions"

let%test_unit "one after the other, from any connection" =
  with_two (fun _ a b (e, c) ->
      let x = session () in
      is "begins" "n" (i 1) (a (plus 1 @ first x 1));
      is "goes on elsewhere" "n" (i 1) (b (insert [ d [ ("_id", i 4) ] ] @ next x 1));
      is "sees itself" "cursor.firstBatch" (l [ d [ ("_id", i 1); ("n", i 1) ] ]) (a (find [ ("_id", i 1) ] @ next x 1));
      check "no one else does" (n_of (e, c) 1 = Some 0 && List.length (batch (b (find []))) = 3);
      is "committed" "ok" (i 1) (b ~db:"admin" (commit @ next x 1));
      check "all of it" (n_of (e, c) 1 = Some 1 && List.length (batch (b (find []))) = 4);
      is "again, as if it had not been heard" "ok" (i 1) (a ~db:"admin" (commit @ next x 1));
      is "it is over" "code" (i 256) (a (find [] @ next x 1));
      is "nor can it be begun again" "code" (i 117) (a (find [] @ first x 1));
      ignore (a (plus 1 @ first x 2));
      is "given up" "ok" (i 1) (a ~db:"admin" (abort @ next x 2));
      check "nothing of it is there" (n_of (e, c) 1 = Some 1);
      let after = a (find [] @ next x 2) in
      is "it is gone" "code" (i 251) after;
      is "so the driver begins anew" "errorLabels" transient after)

let%test_unit "what is open and idle can be seen" =
  with_two (fun _ a b _ ->
      let x = session () in
      let seen options = batch (b ~db:"admin" [ ("aggregate", i 1); ("pipeline", l [ d [ ("$currentOp", d options) ] ]); ("cursor", d []) ]) in
      let of_type kind found = List.filter (fun op -> Bson.get op "type" = Some (s kind)) found in
      let sessions found = List.length (of_type "idleSession" found) and cursors found = of_type "idleCursor" found in
      ignore (a (plus 1 @ first x 7));
      let told = b ~db:"admin" [ ("currentOp", i 1); ("type", s "idleSession") ] in
      is "a transaction that waits for its client" "inprog.0.transaction.parameters.txnNumber" (Int64 7L) told;
      is "whose it is" "inprog.0.lsid.id" (get "id" x) told;
      check "as a stage, unless it is not asked for" (sessions (seen []) = 1 && sessions (seen [ ("idleSessions", Bson.Bool false) ]) = 0);
      ignore (a ~db:"admin" (abort @ next x 7));
      check "it is over" (sessions (seen []) = 0);
      let id = get "cursor.id" (a (find [] @ [ ("batchSize", i 1) ])) in
      check "a cursor only if it is asked for" (cursors (seen []) = []);
      (match cursors (seen [ ("idleCursors", yes) ]) with
       | [ c ] ->
         is "which one" "cursor.cursorId" id c;
         is "of what" "ns" (s "t.c") c;
         is "and what it was" "cursor.originatingCommand.find" (s "c") c
       | _ -> check "one cursor" false);
      ignore (a [ ("killCursors", s "c"); ("cursors", l [ id ]) ]);
      check "nor that" (cursors (seen [ ("idleCursors", yes) ]) = []))

let%test_unit "an error ends it" =
  with_two (fun _ a _ here ->
      let x = session () in
      ignore (a (plus 1 @ first x 1));
      let refused = a (insert [ d [ ("_id", i 2) ] ] @ next x 1) in
      is "a duplicate" "writeErrors.0.code" (i 11000) refused;
      is "with it all else" "code" (i 251) (a ~db:"admin" (commit @ next x 1));
      check "is gone" (n_of here 1 = Some 0);
      ignore (a (plus 1 @ first x 2));
      is "what cannot be read" "code" (i 40415) (a (("find", s "c") :: ("nonsense", yes) :: next x 2));
      is "or cannot be done there" "code" (i 263) (a (("count", s "c") :: next x 2));
      is "or is asked of another version" "code" (i 347) (a (find [] @ (("apiVersion", s "1") :: next x 2)));
      is "changes nothing" "ok" (i 1) (a ~db:"admin" (commit @ next x 2));
      check "and it is all there" (n_of here 1 = Some 1))

let%test_unit "thousands that have read and think do not keep others from reading" =
  with_two (fun _ a b _ ->
      let first_find x = a (find [ ("_id", i 2) ] @ first x 1) and more x = a (find [ ("_id", i 3) ] @ next x 1) in
      let sessions = List.init 1100 (fun _ -> session ()) in
      let begun = List.map first_find sessions in
      check "all of them have" (List.for_all (fun answer -> List.length (batch answer) = 1) begun);
      is "others read" "cursor.firstBatch.0.n" (i 0) (b (find [ ("_id", i 1) ]));
      check "each goes on" (List.for_all (fun x -> List.length (batch (more x)) = 1) sessions);
      ignore (b (set 2 [ ("n", i 5) ]));
      let again x = a (find [ ("_id", i 2) ] @ next x 1) in
      check "and sees it as it was" (List.for_all (fun x -> get "cursor.firstBatch.0.n" (again x) = i 0) sessions))

let%test_unit "of those that hold more old states than there is room for, the one that is silent for the longest time ends" =
  with_two (fun _ a b _ ->
      let sessions = Array.init 520 (fun _ -> session ()) in
      let begin_ n x =
        let answer = a (find [ ("_id", i 2) ] @ first x 1) in
        (* one of the oldest ones is not silent *)
        if n > 0 then ignore (a (find [ ("_id", i 3) ] @ next sessions.(0) 1));
        ignore (b (set 2 [ ("n", i (n + 1)) ]));
        get "cursor.firstBatch.0.n" answer = i n
      in
      check "each begins in a state of its own" (Array.for_all Fun.id (Array.mapi begin_ sessions));
      let sees n = get "cursor.firstBatch.0.n" (a (find [ ("_id", i 2) ] @ next sessions.(n) 1)) in
      check "the one that goes on is there" (sees 0 = i 0);
      is "one that was silent is not" "errorLabels" transient (a (find [ ("_id", i 2) ] @ next sessions.(1) 1));
      check "nor are the next ones" (List.for_all (fun n -> sees n = Null) (List.init 19 succ));
      check "and all others see what they saw" (List.for_all (fun n -> sees (n + 30) = i (n + 30)) (List.init 490 Fun.id)))

let%test_unit "what others write meanwhile" =
  with_two (fun _ a b (e, c) ->
      let x = session () and y = session () in
      let quickly what f =
        let since = Unix.gettimeofday () in
        f ();
        check what (Unix.gettimeofday () -. since < 0.5)
      in
      let program id n = ignore (Burrow.Engine.update e c ~multi:false ~upsert:false (d [ ("_id", i id) ]) (d [ ("$set", d [ ("n", i n) ]) ])) in
      ignore (a (plus 1 @ first x 1));
      quickly "the program does not wait for a client that thinks" (fun () -> program 2 7);
      is "it goes on, and what it wrote is still there" "cursor.firstBatch.0.n" (i 1) (a (find [ ("_id", i 1) ] @ next x 1));
      quickly "nor does another client" (fun () -> ignore (b (set 3 [ ("n", i 8) ])));
      is "committed" "ok" (i 1) (a ~db:"admin" (commit @ next x 1));
      check "beside what the others wrote" (List.map (n_of (e, c)) [ 1; 2; 3 ] = [ Some 1; Some 7; Some 8 ]);
      ignore (a (find [ ("_id", i 1) ] @ first x 2));
      program 1 50;
      is "it reads from one moment" "cursor.firstBatch.0.n" (i 1) (a (find [ ("_id", i 1) ] @ next x 2));
      let conflict = a (plus 1 @ next x 2) in
      is "but cannot write on what has changed since" "code" (i 112) conflict;
      is "and is to be done again" "errorLabels" transient conflict;
      check "nothing was lost" (n_of (e, c) 1 = Some 50);
      ignore (a (plus 1 @ first x 3));
      is "of two that change the same the second is told at once" "code" (i 112) (b (plus 1 @ first y 1));
      is "and the first one is not disturbed" "ok" (i 1) (a ~db:"admin" (commit @ next x 3));
      check "so that none is lost" (n_of (e, c) 1 = Some 51);
      ignore (a (plus 2 @ first x 4));
      program 2 100;
      is "the program does not heed them, and then it is the transaction that is too late" "code" (i 112) (a ~db:"admin" (commit @ next x 4));
      check "with nothing of it" (n_of (e, c) 2 = Some 100))

let%test_unit "a client that writes waits for the transactions in its way" =
  with_two (fun _ a b (e, c) ->
      let x = session () and order = ref [] in
      let did what = order := what :: !order in
      ignore (a (plus 1 @ first x 1));
      let others =
        [ (fun () -> is "one" "nModified" (i 1) (b (plus 1)); did "wrote");
          (fun () -> ignore (b [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("n", i 1) ]); ("name", s "n_1") ] ]) ]); did "indexed") ]
      in
      let the_transaction () =
        Eio_unix.sleep 0.05;
        is "it still sees the state without them" "cursor.firstBatch.0.n" (i 1) (a (find [ ("_id", i 1) ] @ next x 1));
        did "committed";
        is "committed" "ok" (i 1) (a ~db:"admin" (commit @ next x 1))
      in
      Eio.Fiber.all (the_transaction :: others);
      check "after it" (List.nth !order 2 = "committed" && n_of (e, c) 1 = Some 2 && List.length (Burrow.Engine.indexes c) = 1);
      (* what comes before that in the same command is done, whatever becomes of the rest *)
      ignore (a (plus 2 @ first x 2));
      let plus_one id = d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$inc", d [ ("n", i 1) ]) ]) ] in
      let two = [ ("update", s "c"); ("updates", l (List.map plus_one [ 3; 2 ])) ] in
      is "it does not wait for ever" "code" (i 50) (b (two @ [ ("maxTimeMS", i 50) ]));
      check "the first of two" (List.map (n_of (e, c)) [ 2; 3 ] = [ Some 0; Some 1 ]);
      let ended = ref Bson.Null in
      Eio.Fiber.all
        [ (fun () -> ended := b (two @ [ ("comment", s "waits") ]));
          (fun () ->
            Eio_unix.sleep 0.05;
            let ops = batch (a ~db:"admin" [ ("aggregate", i 1); ("pipeline", l [ d [ ("$currentOp", d []) ] ]); ("cursor", d []) ]) in
            match List.find_opt (fun op -> get "command.comment" op = s "waits") ops with
            | Some op -> ignore (a ~db:"admin" [ ("killOp", i 1); ("op", get "opid" op) ])
            | None -> fail "nobody sees who waits") ];
      is "and it can be ended" "code" (i 11601) !ended;
      (* a pipeline that finds somebody in its way when it has written the half of it *)
      let from = Burrow.Engine.collection e "from" in
      List.iter (fun n -> ignore (Burrow.Engine.insert e from (d [ ("_id", i n); ("n", i 1000) ]))) (List.init 300 succ);
      let into stage = [ ("aggregate", s "from"); ("pipeline", l [ d [ stage ] ]); ("cursor", d []) ] in
      let merge = into ("$merge", d [ ("into", s "c"); ("whenMatched", l [ d [ ("$set", d [ ("n", d [ ("$add", l [ s "$n"; s "$$new.n" ]) ]) ]) ] ]) ]) in
      let waits command =
        let answer = ref Bson.Null in
        Eio.Fiber.all
          [ (fun () -> answer := b command);
            (fun () -> Eio_unix.sleep 0.05; is "committed" "ok" (i 1) (a ~db:"admin" (commit @ next x 3))) ];
        is "it is done" "ok" (i 1) !answer
      in
      ignore (a (plus 3 @ first x 3));
      waits merge;
      let shown ids = String.concat " " (List.map (fun id -> Option.fold ~none:"-" ~some:string_of_int (n_of (e, c) id)) ids) in
      check_eq "each once" ~show:Fun.id ~expected:"1002 1000 1003 1000" ~got:(shown [ 1; 2; 3; 300 ]);
      ignore (a (plus 3 @ first x 4));
      Eio.Fiber.all
        [ (fun () -> is "one that takes its place" "ok" (i 1) (b (into ("$out", s "c"))));
          (fun () -> Eio_unix.sleep 0.05; is "after that, too" "ok" (i 1) (a ~db:"admin" (commit @ next x 4))) ];
      check_eq "is there as a whole" ~show:Fun.id ~expected:"1000 1000 1000" ~got:(shown [ 1; 3; 300 ]))

let%test_unit "who reads what is hot and writes elsewhere is not in the way" =
  with_two (fun _ a b here ->
      let x = session () in
      let done_ =
        List.init 20 (fun n ->
            ignore (a (find [ ("_id", i 1) ] @ first x (n + 1)));
            ignore (b (plus 1));
            ignore (a (plus 2 @ next x (n + 1)));
            ignore (b (plus 1));
            get "ok" (a ~db:"admin" (commit @ next x (n + 1))))
      in
      check "each at its first try" (List.for_all (( = ) (Bson.Float 1.)) done_ && n_of here 1 = Some 40 && n_of here 2 = Some 20))

let%test_unit "many clients that count" =
  with_server (fun server ->
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "c" in
      ignore (Burrow.Engine.insert e c (d [ ("_id", i 1); ("n", i 0) ]));
      let again = ref 0 in
      let client () =
        let c = server.connect () and x = session () in
        let run ?(db = "t") command = Client.ask c ~db command in
        let rec transaction number left =
          if left > 0 then begin
            let n = Option.get (Bson.as_float (get "cursor.firstBatch.0.n" (run (find [ ("_id", i 1) ] @ first x number)))) in
            let wrote = run (set 1 [ ("n", i (int_of_float n + 1)) ] @ next x number) in
            let done_ = get "ok" wrote = Float 1. && get "ok" (run ~db:"admin" (commit @ next x number)) = Float 1. in
            if not done_ then incr again;
            transaction (number + 1) (if done_ then left - 1 else left)
          end
        in
        transaction 1 10
      in
      Eio.Fiber.all (List.init 8 (fun _ -> client));
      check_eq (Printf.sprintf "each once, after %d in vain" !again) ~show:string_of_int ~expected:80 ~got:(Option.get (n_of (e, c) 1)))

let%test_unit "many clients that each move money between two of ten accounts" =
  with_server (fun server ->
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "c" in
      List.iter (fun n -> ignore (Burrow.Engine.insert e c (d [ ("_id", i n); ("n", i 100) ]))) (List.init 10 Fun.id);
      let sum () = Bson.get_int (List.hd (Burrow.Engine.aggregate e c [ d [ ("$group", d [ ("_id", Bson.Null); ("n", d [ ("$sum", s "$n") ]) ]) ] ])) "n" in
      let clients = 12 and each = 15 and most = ref 0 and moved = ref 0 in
      let client number () =
        let c = server.connect () and x = session () and random = Random.State.make [| number |] and txn = ref 0 in
        let run ?(db = "t") command = Client.ask c ~db command in
        let ok answer = get "ok" answer = Float 1. && get "writeErrors" answer = Null in
        let add n id = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$inc", d [ ("n", i n) ]) ]) ] ]) ] in
        let rec move ~from ~into amount tries =
          incr txn;
          most := max !most tries;
          let out = ok (run (add (-amount) from @ first x !txn)) in
          let is_done = out && ok (run (add amount into @ next x !txn)) && ok (run ~db:"admin" (commit @ next x !txn)) in
          if is_done then incr moved
          else begin
            (* as a driver does it, who comes too late lets the others go on for a moment *)
            Eio_unix.sleep (Random.State.float random (0.0005 *. Float.pow 2. (float_of_int (min tries 6))));
            if tries < 100 then move ~from ~into amount (tries + 1)
          end
        in
        for _ = 1 to each do
          let from = Random.State.int random 10 in
          move ~from ~into:((from + 1 + Random.State.int random 9) mod 10) (1 + Random.State.int random 20) 1
        done
      in
      Eio.Fiber.all (List.init clients client);
      check_eq "all of them" ~show:string_of_int ~expected:(clients * each) ~got:!moved;
      check (Printf.sprintf "after %d tries at most" !most) (!most < 50);
      check_eq "none is lost and none made" ~show:string_of_int ~expected:1000 ~got:(Option.get (sum ())))

let%test_unit "what all of them together may take of the memory" =
  with_server (fun server ->
      let engine name () = Burrow.Databases.get server.databases name in
      let all = Transaction.none ~bytes:4_500_000 ~databases:(fun () -> []) in
      let begin_ () = Transaction.start all ~over:(fun ~committed:_ -> ()) in
      let write t kilobytes =
        let running = Running.start () in
        let insert () =
          let e = Transaction.engine t "t" (engine "t") in
          for _ = 1 to kilobytes / 100 do ignore (Burrow.Engine.insert e (Burrow.Engine.collection e "c") (d [ ("text", s (String.make 100_000 'x')) ])) done;
          Answer.values []
        in
        match Transaction.run t running insert with (_ : Answer.t) -> `Done | exception Query.Refused.Refused (code, _) -> `Refused code
      in
      let large = begin_ () and small = begin_ () and last = begin_ () in
      check "there is room" (write large 3000 = `Done && write small 500 = `Done);
      check "who goes beyond it is refused" (write last 1500 = `Refused 388 && Transaction.is_over last);
      check "and the others go on" (write large 100 = `Done && write small 100 = `Done);
      Transaction.abort large "given up";
      check "there is room again when one is over" (write (begin_ ()) 1500 = `Done && not (Transaction.is_over small)))

let%test_unit "collections and indexes in a transaction" =
  with_two (fun _ a b (e, _) ->
      let x = session () in
      let index = [ ("createIndexes", s "new"); ("indexes", l [ d [ ("key", d [ ("k", i 1) ]); ("name", s "k_1"); ("unique", yes) ] ]) ] in
      let names () = List.map (get "name") (batch (b [ ("listCollections", i 1); ("nameOnly", yes) ])) in
      is "an index of what is made in it" "numIndexesAfter" (i 2) (a (index @ first x 1));
      ignore (a (insert ~into:"new" [ d [ ("_id", i 1); ("k", i 1) ] ] @ next x 1));
      is "holds there" "writeErrors.0.code" (i 11000) (a (insert ~into:"new" [ d [ ("_id", i 2); ("k", i 1) ] ] @ next x 1));
      check "with an error nothing is left" (names () = [ s "c" ] && Burrow.Engine.collection_opt e "new" = None);
      ignore (a (index @ first x 2));
      ignore (a (insert ~into:"new" [ d [ ("_id", i 1); ("k", i 1) ] ] @ next x 2));
      check "no one else sees it" (names () = [ s "c" ] && batch (b (find ~from:"new" [])) = []);
      is "it does" "cursor.firstBatch.0.k" (i 1) (a (find ~from:"new" [ ("k", i 1) ] @ next x 2));
      ignore (a ~db:"admin" (commit @ next x 2));
      check "until then" (names () = [ s "c"; s "new" ] && List.length (batch (b [ ("listIndexes", s "new") ])) = 2);
      is "of another collection it is refused" "code" (i 263) (a ([ ("createIndexes", s "c"); List.nth index 1 ] @ first x 3)))

let%test_unit "cursors" =
  with_two (fun _ a b _ ->
      let x = session () in
      ignore (b (insert (List.init 300 (fun n -> d [ ("_id", i (n + 10)) ]))));
      let first_ = a (find [] @ first x 1) in
      ignore (b (insert [ d [ ("_id", i 1000) ] ]));
      let more = [ ("getMore", cursor first_); ("collection", s "c") ] in
      is "belongs to the transaction" "code" (i 50741) (b (more @ [ ("lsid", x) ]));
      let rest = b (more @ next x 1) in
      check_eq "and to its moment" ~show:string_of_int ~expected:303 ~got:(List.length (batch first_) + List.length (batch rest));
      let open_ = a (find [] @ first x 2) in
      ignore (a ~db:"admin" (abort @ next x 2));
      is "ends with it" "code" (i 43) (a [ ("getMore", cursor open_); ("collection", s "c"); ("lsid", x) ]);
      let ops = l (List.init 3 (fun n -> d [ ("insert", i 0); ("document", d [ ("_id", i (n + 2000)) ]) ])) and one = ("cursor", d [ ("batchSize", i 1) ]) in
      let wrote = a ~db:"admin" ([ ("bulkWrite", i 1); ("ops", ops); ("nsInfo", l [ d [ ("ns", s "t.c") ] ]); one ] @ first x 3) in
      let rest = a ~db:"admin" ([ ("getMore", cursor wrote); ("collection", s "$cmd.bulkWrite") ] @ next x 3) in
      check_eq "or is of what it did, asked in another database" ~show:string_of_int ~expected:2 ~got:(List.length (batch rest));
      is "and ends nothing" "ok" (i 1) (a ~db:"admin" (commit @ next x 3)))

let%test_unit "the end of a session" =
  with_two (fun _ a b here ->
      let x = session () in
      ignore (a (plus 1 @ first x 1));
      is "ended" "ok" (i 1) (b [ ("endSessions", l [ x ]) ]);
      is "with its transaction" "errorLabels" transient (a (plus 1 @ next x 1));
      let y = session () in
      ignore (a (plus 1 @ first y 1));
      is "killed" "ok" (i 1) (b [ ("killSessions", l [ y ]) ]);
      is "as well" "code" (i 251) (a ~db:"admin" (commit @ next y 1));
      check "nothing of it is there" (n_of here 1 = Some 0);
      let z = session () in
      let open_ by = a (find [] @ [ ("batchSize", i 1); ("lsid", by) ]) in
      let of_x = open_ x and of_z = open_ z in
      let more by first = a [ ("getMore", cursor first); ("collection", s "c"); ("batchSize", i 1); ("lsid", by) ] in
      ignore (b [ ("endSessions", l (List.init 20_000 (fun _ -> session ()) @ [ x ])) ]);
      is "its cursor ends with it, among many" "code" (i 43) (more x of_x);
      is "and that of another one goes on" "ok" (i 1) (more z of_z))

let%test_unit "which sessions there are" =
  with_two (fun _ a b _ ->
      let list ?(more = []) spec = a (("aggregate", i 1) :: ("pipeline", l [ d [ ("$listLocalSessions", d spec) ] ]) :: ("cursor", d []) :: more) in
      let listed ?more spec = List.sort compare (List.map (get "_id.id") (batch (list ?more spec))) in
      let same what expected got = check what (List.sort compare (List.map (get "id") expected) = got) in
      let x = session () and y = session () and ann = ("users", l [ d [ ("user", s "ann"); ("db", s "t") ] ]) in
      same "none" [] (listed []);
      ignore (b (plus 1 @ numbered x 1 []));
      same "that of a write" [ x ] (listed []);
      same "and that in which it is asked" [ x; y ] (listed [] ~more:[ ("lsid", y) ]);
      same "of nobody by that name" [] (listed [ ann ]);
      is "hers or those of all" "code" (i 12) (list [ ("allUsers", yes); ann ]))

let%test_unit "a write that comes twice" =
  let dir = directory () and x = ref Bson.Null in
  with_server ~dir (fun server ->
      x := session ();
      let run command = Client.ask (server.connect ()) ~db:"t" command in
      let once command = let first = run command in (first, run command) in
      ignore (run (insert [ d [ ("_id", i 1); ("n", i 0) ]; d [ ("_id", i 2); ("n", i 0) ] ]));
      let a, b = once (plus 1 @ numbered !x 1 []) in
      is "is done" "nModified" (i 1) a;
      is "is answered the same" "nModified" (i 1) b;
      is "and says so" "retriedStmtIds" (l [ i 0 ]) b;
      is "done once" "cursor.firstBatch.0.n" (i 1) (run (find [ ("_id", i 1) ]));
      let docs = insert [ d [ ("_id", i 3) ]; d [ ("_id", i 1) ]; d [ ("_id", i 4) ] ] in
      let a, b = once (docs @ numbered !x 2 [ ("ordered", Bson.bool false) ]) in
      is "two of three" "n" (i 2) a;
      is "the same two" "n" (i 2) b;
      is "were there" "retriedStmtIds" (l [ i 0; i 2 ]) b;
      is "and the third is refused again" "writeErrors.0.code" (i 11000) b;
      let modify = [ ("findAndModify", s "c"); ("query", d [ ("_id", i 2) ]); ("update", d [ ("$inc", d [ ("n", i 1) ]) ]); ("new", yes) ] in
      let a, b = once (modify @ numbered !x 3 []) in
      is "a document" "value.n" (i 1) a;
      is "the same document" "value.n" (i 1) b;
      let a, b = once ([ ("delete", s "c"); ("deletes", l [ d [ ("q", d []); ("limit", i 1) ] ]) ] @ numbered !x 4 []) in
      check "one is deleted" (get "n" a = Int 1 && get "n" b = Int 1);
      is "one" "n" (i 3) (run [ ("count", s "c") ]);
      is "an older one is too late" "code" (i 225) (run (plus 2 @ numbered !x 3 []));
      is "several at once cannot be done twice" "writeErrors.0.code" (i 72)
        (run ([ ("update", s "c"); ("updates", l [ d [ ("q", d []); ("u", d [ ("$set", d [ ("z", i 1) ]) ]); ("multi", yes) ] ]) ] @ numbered !x 5 []));
      ignore (run (plus 2 @ numbered !x 6 []));
      ignore (run (plus 2 @ first !x 7));
      ignore (Client.ask (server.connect ()) ~db:"admin" (commit @ next !x 7)));
  (* the client has not heard, and the server has begun anew *)
  with_server ~dir (fun server ->
      let run ?(db = "t") command = Client.ask (server.connect ()) ~db command in
      is "the commit was heard of" "ok" (i 1) (run ~db:"admin" (commit @ next !x 7));
      is "another was not" "code" (i 251) (run ~db:"admin" (commit @ next !x 8));
      is "an older write" "code" (i 225) (run (plus 2 @ numbered !x 6 []));
      ignore (run (plus 2 @ numbered !x 9 []));
      is "once" "cursor.firstBatch.0.n" (i 4) (run (find [ ("_id", i 2) ])));
  with_server ~dir (fun server ->
      let run command = Client.ask (server.connect ()) ~db:"t" command in
      is "is known after a restart" "retriedStmtIds" (l [ i 0 ]) (run (plus 2 @ numbered !x 9 []));
      is "and not done again" "cursor.firstBatch.0.n" (i 4) (run (find [ ("_id", i 2) ])))
