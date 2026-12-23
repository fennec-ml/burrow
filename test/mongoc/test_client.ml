let%test_unit "answers and refusals [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let run = Client.run (Client.connect ~sw:t.sw t.uri) ~db:t.name in
      check_eq "ping" ~expected:(Some 1.) ~got:(Option.bind (Bson.get (run [ ("ping", i 1) ]) "ok") Bson.as_float);
      refused 59 (fun () -> run [ ("noSuchThing", i 1) ]);
      ignore (run [ ("insert", s "c"); ("documents", Bson.array [ d [ ("_id", i 1) ] ]) ]);
      refused 11000 (fun () -> run [ ("insert", s "c"); ("documents", Bson.array [ d [ ("_id", i 1) ] ]) ]))

let%test_unit "an address with a mistake, and a server that is not there" =
  within (fun _ ->
      Eio.Switch.run @@ fun sw ->
      check_raises "mistake" (function Invalid_argument _ -> true | _ -> false) (fun () -> Client.connect ~sw "mongodb://");
      let c = Client.connect ~sw "mongodb://127.0.0.1:1/?serverSelectionTimeoutMS=200" in
      check_raises "nobody" (function Client.Unreachable _ -> true | _ -> false) (fun () -> Client.run c ~db:"admin" [ ("ping", i 1) ]))

let%test_unit "after its switch it is closed, not dangling [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Eio.Switch.run (fun sw -> Client.connect ~sw t.uri) in
      check_raises "closed" (function Client.Unreachable _ -> true | _ -> false) (fun () -> Client.run c ~db:"admin" [ ("ping", i 1) ]))

(* another program, that is another connection, changes what a transaction works on *)
let%test_unit "a transaction that lost against another program runs again [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" and one = d [ ("_id", s "a") ] in
      ignore (Burrow_db.insert c (d [ ("_id", s "a"); ("n", i 0) ]));
      let other = Client.run (Client.connect ~sw:t.sw t.uri) ~db:t.name in
      let bump = d [ ("$inc", d [ ("n", i 1) ]) ] in
      let runs = ref 0 and committed = ref 0 in
      Burrow_db.transaction (fun () ->
          incr runs;
          Burrow_db.on_commit (fun () -> incr committed);
          ignore (Burrow_db.find c (Backend.query ()));
          if !runs = 1 then
            ignore (other [ ("update", s "c"); ("updates", Bson.array [ d [ ("q", one); ("u", bump) ] ]) ]);
          ignore (Burrow_db.update c ~multi:false ~upsert:false one bump));
      check_eq "twice, and committed once" ~expected:(2, 1) ~got:(!runs, !committed);
      check_eq "both changes" ~expected:[ Some 2 ] ~got:(List.map (fun d -> Bson.get_int d "n") (Burrow_db.find c (Backend.query ()))))

let%test_unit "a validator that is there already is left alone [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" in
      let requires field = Some (d [ ("$jsonSchema", d [ ("required", Bson.array [ s field ]) ]) ]) in
      let point mode data = ignore (t.admin [ ("configureFailPoint", s "failCommand"); ("mode", s mode); ("data", d data) ]) in
      Burrow_db.ensure_validator c (requires "a");
      point "alwaysOn" [ ("failCommands", Bson.array [ s "collMod" ]); ("errorCode", i 13) ];
      Burrow_db.ensure_validator c (requires "a");
      refused 13 (fun () -> Burrow_db.ensure_validator c (requires "b"));
      point "off" [];
      Burrow_db.ensure_validator c (requires "b");
      refused 121 (fun () -> Burrow_db.insert c (d [ ("a", i 1) ])))

let%test_unit "many at once [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" in
      Eio.Fiber.List.iter (fun n -> ignore (Burrow_db.insert c (d [ ("n", i n) ]))) (List.init 500 Fun.id);
      check_eq "all there" ~expected:500 ~got:(Burrow_db.count c (d [])))

let () = exit (run ())
