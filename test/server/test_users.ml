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

(* A clerk whose rights are said anew for each question, in the database shop, where there are an open and a secret collection. *)
let with_rights f =
  with_logins (fun connect ->
      may "the first" (connect ()) ~db:"admin" root;
      let boss = connect ~login:("boss", "sesame") () in
      let run ?(db = "shop") command = ignore (Client.run boss ~db command) in
      let has rights =
        let privilege (db, name, actions) = d [ ("resource", d [ ("db", s db); ("collection", s name) ]); ("actions", l (List.map s actions)) ] in
        run ~db:"admin" [ ("updateRole", s "some"); ("privileges", l (List.map privilege rights)) ]
      in
      run ~db:"admin" [ ("createRole", s "some"); ("roles", l []); ("privileges", l []) ];
      run ~db:"admin" [ ("createUser", s "clerk"); ("pwd", s "c"); ("roles", l [ s "some" ]) ];
      List.iter (fun name -> run [ ("insert", s name); ("documents", l [ d [ ("_id", s name) ] ]) ]) [ "open"; "secret" ];
      f ~run ~has (connect ~login:("clerk", "c") ()))

let%test_unit "nobody sees more by changing a view" =
  with_rights (fun ~run ~has clerk ->
      let own = ("shop", "v", [ "find"; "collMod" ]) and sees name = ("shop", name, [ "find" ]) in
      let shows on stages = [ ("viewOn", s on); ("pipeline", l stages) ] and union = d [ ("$unionWith", s "secret") ] in
      let change more = ("collMod", s "v") :: more and shop = "shop" in
      run (("create", s "v") :: shows "open" []);
      has [ own ];
      may_not "nor what one could not see before" clerk ~db:shop (change (shows "open" []));
      may_not "a secret" clerk ~db:shop (change (shows "secret" []));
      has [ own; sees "open" ];
      may_not "beside what is open" clerk ~db:shop (change (shows "open" [ union ]));
      let join = d [ ("$lookup", d [ ("from", s "secret"); ("pipeline", l []); ("as", s "b") ]) ] in
      may_not "or within that" clerk ~db:shop (change (shows "open" [ d [ ("$facet", d [ ("a", l [ join ]) ]) ] ]));
      refused 72 (fun () -> Client.run clerk ~db:shop (change [ ("pipeline", l [ union ]) ]));
      refused 72 (fun () -> Client.run clerk ~db:shop (change [ ("viewOn", s "secret") ]));
      may "what one sees anyway" clerk ~db:shop (change (shows "open" [ d [ ("$limit", i 5) ] ]));
      is "and only that" "cursor.firstBatch" (l [ d [ ("_id", s "open") ] ]) (Client.run clerk ~db:shop [ ("find", s "v") ]);
      has [ own; sees "open"; sees "secret" ];
      may "both, if one may see both" clerk ~db:shop (change (shows "open" [ union ]));
      has [ ("shop", "v", [ "collMod" ]) ];
      may "anything, if one cannot look at the view" clerk ~db:shop (change (shows "secret" []));
      may_not "which one cannot" clerk ~db:shop [ ("find", s "v") ])

let%test_unit "nobody sees more by giving it another name" =
  with_rights (fun ~run ~has clerk ->
      let short = ("shop", "", [ "renameCollectionSameDB" ]) and on ?(db = "shop") name actions = (db, name, actions) in
      let rename ?(over = false) from into = [ ("renameCollection", s from); ("to", s into) ] @ if over then [ ("dropTarget", yes) ] else [] in
      let may what = may what clerk ~db:"admin" and may_not what = may_not what clerk ~db:"admin" in
      let back from into = run ~db:"admin" (rename from into) in
      let fresh = rename "shop.secret" "shop.fresh" and over_open = rename ~over:true "shop.secret" "shop.open" in
      let done_ what = may what fresh; back "shop.fresh" "shop.secret" in
      has [ short; on "open" [ "find" ] ];
      may_not "the name of something that one can see" over_open;
      has [ short; on "fresh" [ "find" ] ];
      may_not "one that one could see" fresh;
      has [ short; on "fresh" [ "find"; "insert"; "createIndex" ]; on "secret" [ "dropCollection" ] ];
      may_not "nor with all other rights" fresh;
      has [ short ];
      done_ "one sees neither";
      has [ short; on "secret" [ "find" ] ];
      done_ "one saw it before";
      has [ short; on "secret" [ "find" ]; on "fresh" [ "find" ] ];
      done_ "one sees both";
      may_not "but not over another that one may not drop" over_open;
      has [ short ];
      may_not "whether one sees it or not" over_open;
      has [ short; on "open" [ "dropCollection" ] ];
      may "over one that one may drop" over_open;
      back "shop.open" "shop.secret";
      run [ ("insert", s "open"); ("documents", l [ d [ ("_id", s "open") ] ]) ];
      (* what else one would have to do for it *)
      let copy = [ "insert"; "createIndex" ] and away = on "secret" [ "find"; "dropCollection" ] in
      has [ on "fresh" copy; away ];
      done_ "one could do it by hand";
      has [ on "open" copy; away ];
      may_not "nor over another by hand" over_open;
      let elsewhere = rename "shop.secret" "other.c" and over_another = rename ~over:true "shop.secret" "other.c" and there = on ~db:"other" "c" in
      has [ there copy; away ];
      may "into another database" elsewhere;
      back "other.c" "shop.secret";
      run ~db:"other" [ ("insert", s "c"); ("documents", l [ d [] ]) ];
      may_not "but not over another there" over_another;
      has [ there ("dropCollection" :: copy); away ];
      may "over one that one may drop" over_another;
      back "other.c" "shop.secret";
      has [ on "open" ("dropCollection" :: copy); away ];
      may "here as well" over_open)

let%test_unit "what a $merge needs is what it does" =
  with_rights (fun ~run:_ ~has clerk ->
      let needs actions (matched, not_matched) =
        let merge = d [ ("$merge", d [ ("into", s "kept"); ("whenMatched", matched); ("whenNotMatched", s not_matched) ]) ] in
        let command = [ ("aggregate", s "open"); ("pipeline", l [ merge ]); ("cursor", d []) ] in
        let with_ those = has [ ("shop", "open", [ "find" ]); ("shop", "kept", those) ] in
        let without action = with_ (List.filter (( <> ) action) [ "insert"; "update"; "remove" ]); may_not (Bson.to_string merge) clerk ~db:"shop" command in
        List.iter without actions;
        with_ actions;
        may (Bson.to_string merge) clerk ~db:"shop" command
      in
      let stages = l [ d [ ("$set", d [ ("a", i 1) ]) ] ] in
      needs [ "insert" ] (s "fail", "insert");
      List.iter (fun matched -> needs [ "insert"; "update" ] (matched, "insert")) [ s "replace"; s "merge"; s "keepExisting"; stages ];
      List.iter (fun matched -> needs [ "update" ] (matched, "discard")) [ s "replace"; s "merge"; stages ])

let%test_unit "every command says who may give it" =
  let without = List.filter (fun (c : Commands.t) -> c.name <> "explain" && not (List.mem_assoc c.name Access.rules)) (Commands.all ()) in
  check_eq "none is without a rule" ~show:(String.concat " ") ~expected:[] ~got:(List.map (fun (c : Commands.t) -> c.name) without)
