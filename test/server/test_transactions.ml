(* Transactions of clients, and writes that a driver sends again because it has heard nothing of them. What a refusal says and
   does was asked of a mongod 8.3. *)

open Support

let session () : Bson.t = Document [ ("id", Binary { subtype = 4; data = Mirage_crypto_rng.generate 16 }) ]
let numbered session n more = [ ("lsid", session); ("txnNumber", Bson.Int64 (Int64.of_int n)) ] @ more
let next session n = numbered session n [ ("autocommit", Bson.bool false) ]
let first session n = next session n @ [ ("startTransaction", yes) ]
let insert ?(into = "c") docs = [ ("insert", s into); ("documents", l docs) ]
let find ?(from = "c") filter = [ ("find", s from); ("filter", d filter) ]
let set id fields = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$set", d fields) ]) ] ]) ]
let plus id = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d [ ("$inc", d [ ("n", i 1) ]) ]) ] ]) ]
let commit = [ ("commitTransaction", i 1) ]
let abort = [ ("abortTransaction", i 1) ]
let transient = l [ s "TransientTransactionError" ]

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
      (* what they saw is not so any more, and the first ones have no snapshot in which it is *)
      let again x = a (find [ ("_id", i 2) ] @ next x 1) in
      is "the last one sees it as it was" "cursor.firstBatch.0.n" (i 0) (again (List.nth sessions 1099));
      is "the first one begins anew" "code" (i 112) (again (List.hd sessions)))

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
      ignore (b (plus 1 @ first y 1));
      is "of two that change the same" "ok" (i 1) (b ~db:"admin" (commit @ next y 1));
      is "the other does it after that, for its answers are the same" "ok" (i 1) (a ~db:"admin" (commit @ next x 3));
      check "so that none is lost" (n_of (e, c) 1 = Some 52))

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

let%test_unit "collections and indexes in a transaction" =
  with_two (fun _ a b (e, _) ->
      let x = session () in
      let index = [ ("createIndexes", s "new"); ("indexes", l [ d [ ("key", d [ ("k", i 1) ]); ("name", s "k_1"); ("unique", yes) ] ]) ] in
      let names () = List.map (get "name") (batch (b [ ("listCollections", i 1); ("nameOnly", yes) ])) in
      ignore (a (insert ~into:"new" [ d [ ("_id", i 1); ("k", i 1) ] ] @ first x 1));
      is "an index of what was made in it" "numIndexesAfter" (i 2) (a (index @ next x 1));
      is "holds there" "writeErrors.0.code" (i 11000) (a (insert ~into:"new" [ d [ ("_id", i 2); ("k", i 1) ] ] @ next x 1));
      check "with an error nothing is left" (names () = [ s "c" ] && Burrow.Engine.collection_opt e "new" = None);
      ignore (a (insert ~into:"new" [ d [ ("_id", i 1); ("k", i 1) ] ] @ first x 2));
      ignore (a (index @ next x 2));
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

let () = exit (run ())
