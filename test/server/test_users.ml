open Support

(* The clients here come over a socket of this machine, as the first user has to. *)
let root = [ ("createUser", s "boss"); ("pwd", s "sesame"); ("roles", l [ s "root" ]) ]
let count = [ ("count", s "c") ]
let insert = [ ("insert", s "c"); ("documents", l [ d [] ]) ]
let quick = [ ("scramSHA256IterationCount", "5000"); ("scramIterationCount", "5000") ]

let with_logins ?dir f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. @@ fun () ->
  Eio.Switch.run @@ fun sw ->
  let dir = match dir with Some dir -> dir | None -> directory () in
  let net = Eio.Stdenv.net env and databases = Burrow.Databases.at ~sw ~durability:No_sync (Filename.concat dir "data") in
  let server = Burrow_server.make ~sw ~login_needed:true databases in
  List.iter (fun (name, value) -> check name (Burrow_server.set_parameter server name value)) quick;
  let addr = `Unix (Filename.concat dir "s") in
  ignore (Burrow_server.listen server ~net addr);
  f (fun ?login () -> Client.connect ~sw ~net ?login addr)

let may what c ~db command = check what (Bson.get (Client.run c ~db command) "ok" <> None)
let may_not what c ~db command = check_raises what (function Query.Refused.Refused (13, _) -> true | _ -> false) (fun () -> Client.run c ~db command)

let%test_unit "the first one is made from this machine, and is there after the next start" =
  let dir = directory () in
  with_logins ~dir (fun connect ->
      let stranger = connect () in
      may_not "nothing without a login" stranger ~db:"shop" count;
      may_not "not of the server either" stranger ~db:"admin" [ ("serverStatus", i 1) ];
      is "there is nothing to see" "databases" (l []) (Client.run stranger ~db:"admin" [ ("listDatabases", i 1) ]);
      may "the first one" stranger ~db:"admin" root;
      may_not "but no second one" stranger ~db:"admin" [ ("createUser", s "other"); ("pwd", s "x"); ("roles", l []) ];
      may "who may do all" (connect ~login:("boss", "sesame") ()) ~db:"shop" insert);
  with_logins ~dir (fun connect ->
      may_not "a stranger sees nothing now" (connect ()) ~db:"admin" [ ("listDatabases", i 1) ];
      refused 18 (fun () -> connect ~login:("boss", "wrong") ());
      let boss = connect ~login:("boss", "sesame") () in
      may "is still there" boss ~db:"shop" count;
      let shown = Client.run boss ~db:"admin" [ ("usersInfo", s "boss") ] in
      is "its roles" "users.0.roles" (l [ d [ ("role", s "root"); ("db", s "admin") ] ]) shown;
      check_eq "nothing of its password" ~expected:None ~got:(Bson.get (get "users.0" shown) "credentials"))

let%test_unit "what changes counts for who is connected already" =
  with_logins (fun connect ->
      may "the first" (connect ()) ~db:"admin" root;
      let boss = connect ~login:("boss", "sesame") () in
      let admin what command = may what boss ~db:"admin" command in
      admin "a clerk" [ ("createUser", s "clerk"); ("pwd", s "c"); ("roles", l [ d [ ("role", s "read"); ("db", s "shop") ] ]) ];
      let clerk = connect ~login:("clerk", "c") () in
      may "reads" clerk ~db:"shop" count;
      may_not "writes nothing" clerk ~db:"shop" insert;
      admin "gets a role" [ ("grantRolesToUser", s "clerk"); ("roles", l [ d [ ("role", s "readWrite"); ("db", s "shop") ] ]) ];
      may "writes" clerk ~db:"shop" insert;
      may_not "elsewhere nothing" clerk ~db:"other" count;
      admin "a role of our own" [ ("createRole", s "looker"); ("roles", l []);
        ("privileges", l [ d [ ("resource", d [ ("db", s "other"); ("collection", s "c") ]); ("actions", l [ s "find" ]) ] ]) ];
      admin "instead" [ ("updateUser", s "clerk"); ("roles", l [ s "looker" ]) ];
      may "this collection" clerk ~db:"other" count;
      may_not "no other" clerk ~db:"other" [ ("count", s "x") ];
      may_not "not the old ones" clerk ~db:"shop" count;
      admin "another password" [ ("updateUser", s "clerk"); ("pwd", s "new") ];
      refused 18 (fun () -> connect ~login:("clerk", "c") ());
      may "with the new one" (connect ~login:("clerk", "new") ()) ~db:"other" count;
      admin "away" [ ("dropUser", s "clerk") ];
      may_not "at once" clerk ~db:"other" count;
      refused 18 (fun () -> connect ~login:("clerk", "new") ()))

(* as mongorestore does *)
let%test_unit "a user from a dump" =
  with_logins (fun connect ->
      may "the first" (connect ()) ~db:"admin" root;
      let boss = connect ~login:("boss", "sesame") () in
      let run = Client.run boss ~db:"admin" in
      let kept = List.hd (batch (run [ ("find", s "system.users") ])) in
      let as_ name more doc =
        let change (field, v) = match field with "_id" -> (field, s ("admin." ^ name)) | "user" -> (field, s name) | _ -> (field, v) in
        Bson.Document (List.map change (Bson.fields doc) @ more)
      in
      let from_here = [ ("authenticationRestrictions", l [ d [ ("clientSource", l [ s "127.0.0.1" ]) ] ]) ] in
      ignore (run [ ("insert", s "system.users"); ("documents", l [ as_ "again" [] kept; as_ "tied" from_here kept ]) ]);
      may "logs in with its old password" (connect ~login:("again", "sesame") ()) ~db:"shop" insert;
      refused 18 (fun () -> connect ~login:("tied", "sesame") ());
      ignore (run [ ("delete", s "system.users"); ("deletes", l [ d [ ("q", d [ ("user", s "again") ]); ("limit", i 1) ] ]) ]);
      refused 18 (fun () -> connect ~login:("again", "sesame") ());
      refused 20 (fun () -> run [ ("drop", s "system.users") ]))

(* mongorestore puts them into collections of their own first *)
let%test_unit "the users of a dump" =
  with_logins (fun connect ->
      let user name = [ ("_id", s ("shop." ^ name)); ("user", s name); ("db", s "shop"); ("roles", l []) ] in
      may "the first" (connect ()) ~db:"admin" root;
      let run = Client.run (connect ~login:("boss", "sesame") ()) ~db:"admin" in
      let dump names = ignore (run [ ("insert", s "tempusers"); ("documents", l (List.map (fun name -> d (user name)) names)) ]) in
      let merge more = ignore (run ([ ("_mergeAuthzCollections", i 1); ("tempUsersCollection", s "admin.tempusers"); ("tempRolesCollection", s "") ] @ more)) in
      let names () = List.map (fun user -> Bson.to_string (get "user" user)) (match get "users" (run [ ("usersInfo", d [ ("forAllDBs", yes) ]) ]) with Array l -> l | _ -> []) in
      let are what expected = check_eq what ~show:(String.concat " ") ~expected ~got:(List.sort compare (names ())) in
      is "mongodump looks at it" "cursor.firstBatch.0.currentVersion" (i 5) (run [ ("find", s "system.version") ]);
      dump [ "ann"; "bob" ];
      merge [ ("drop", Bool false); ("db", s "") ];
      are "beside who is there" [ {|"ann"|}; {|"bob"|}; {|"boss"|} ];
      ignore (run [ ("delete", s "tempusers"); ("deletes", l [ d [ ("q", d [ ("user", s "ann") ]); ("limit", i 1) ] ]) ]);
      merge [ ("drop", yes); ("db", s "shop") ];
      are "instead of those of the same database" [ {|"bob"|}; {|"boss"|} ])

(* as a client does whose address names a database, and no authSource *)
let come server ~by:db (user, password) =
  let c = server.connect () and data text = Bson.Binary { subtype = 0; data = text } in
  let hello = Scram.hello ~user ~nonce:"of its own" in
  let first = Client.run c ~db [ ("saslStart", i 1); ("mechanism", s "SCRAM-SHA-256"); ("payload", data hello) ] in
  let challenge = match get "payload" first with Binary { data; _ } -> data | _ -> "" in
  ignore (Client.run c ~db [ ("saslContinue", i 1); ("conversationId", get "conversationId" first); ("payload", data (fst (Scram.respond ~password ~hello challenge))) ]);
  c

let%test_unit "a user of the program, and those of the databases who have the same name" =
  with_server ~users:[ Burrow_server.user "ops" ~password:"of the program" ] (fun server ->
      let program = ("ops", "of the program") and shop = ("ops", "of the shop") in
      let is_of what db c = is what "authInfo.authenticatedUsers.0.db" (s db) (Client.run c ~db:"admin" [ ("connectionStatus", i 1) ]) in
      let ops = server.connect ~login:program () in
      let create db = Client.run ops ~db [ ("createUser", s "ops"); ("pwd", s (snd shop)); ("roles", l [ s "read" ]) ] in
      is_of "found by way of any database" "admin" (come server ~by:"shop" program);
      refused 51003 (fun () -> create "admin");
      is "another one, there" "ok" (i 1) (create "shop");
      is_of "by way of this database it is that one" "shop" (come server ~by:"shop" shop);
      refused 18 (fun () -> come server ~by:"shop" program);
      is_of "by way of others the program's" "admin" (come server ~by:"other" program);
      refused 20 (fun () -> Client.run ops ~db:"admin" [ ("dropUser", s "ops") ]);
      refused 11 (fun () -> Client.run ops ~db:"other" [ ("dropUser", s "ops") ]);
      is "a client's own goes away" "ok" (i 1) (Client.run ops ~db:"shop" [ ("dropUser", s "ops") ]);
      is_of "and nobody else has the name there" "admin" (come server ~by:"shop" program))

let%test_unit "every command says who may give it" =
  let without = List.filter (fun (c : Commands.t) -> c.name <> "explain" && not (List.mem_assoc c.name Access.rules)) (Commands.all ()) in
  check_eq "none is without a rule" ~show:(String.concat " ") ~expected:[] ~got:(List.map (fun (c : Commands.t) -> c.name) without)

let () = exit (run ())
