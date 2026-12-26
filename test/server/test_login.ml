open Support

let ping = [ ("ping", i 1) ]
let count = [ ("count", s "c") ]
let insert = [ ("insert", s "c"); ("documents", l [ d [] ]) ]
let into other = [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$out", other) ] ]); ("cursor", d []) ]

let users =
  Burrow_server.
    [ user "ada" ~password:"love,lace=";
      user "reader" ~password:"r" ~roles:[ Role.read "shop" ];
      user "writer" ~password:"w" ~roles:[ Role.read_write "shop"; Role.read "*" ] ]

let%test_unit "who may do what" =
  with_server ~users (fun server ->
      let as_ name password = server.connect ~login:(name, password) () in
      let ada = as_ "ada" "love,lace=" and reader = as_ "reader" "r" and writer = as_ "writer" "w" in
      let run c ?(db = "shop") command = Client.run c ~db command in
      let may what c ?db command = check what (Bson.get (run c ?db command) "ok" <> None) in
      let may_not c ?db command = refused 13 (fun () -> run c ?db command) in
      may "everything" ada ~db:"any" insert;
      may "write there" writer insert;
      may "read there" reader count;
      may "read all" writer ~db:"any" count;
      may_not writer ~db:"any" insert;
      may_not reader ~db:"any" count;
      List.iter (may_not reader)
        [ insert; [ ("update", s "c"); ("updates", l []) ]; [ ("delete", s "c"); ("deletes", l []) ]; [ ("findAndModify", s "c"); ("remove", yes) ];
          [ ("create", s "c") ]; [ ("drop", s "c") ]; [ ("dropDatabase", i 1) ]; [ ("createIndexes", s "c"); ("indexes", l []) ];
          [ ("dropIndexes", s "c"); ("index", s "*") ]; [ ("collMod", s "c") ]; into (s "d"); into (d [ ("db", s "shop"); ("coll", s "d") ]);
          [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$merge", s "d") ] ]); ("cursor", d []) ] ];
      may "write through a pipeline" writer (into (s "d"));
      may_not reader ~db:"admin" [ ("renameCollection", s "shop.c"); ("to", s "shop.x") ];
      may_not writer ~db:"admin" [ ("renameCollection", s "shop.c"); ("to", s "any.x") ];
      may "rename there" writer ~db:"admin" [ ("renameCollection", s "shop.d"); ("to", s "shop.x") ];
      let names c = List.map (get "name") (match get "databases" (run c ~db:"admin" [ ("listDatabases", i 1) ]) with Array l -> l | _ -> []) in
      check "sees its databases alone" (names reader = [ s "shop" ] && names ada = [ s "any"; s "shop" ]);
      let status = run reader [ ("connectionStatus", i 1) ] in
      is "who I am" "authInfo.authenticatedUsers.0.user" (s "reader") status;
      is "what I may" "authInfo.authenticatedUserRoles.0" (d [ ("role", s "read"); ("db", s "shop") ]) status;
      let sessions ?(users = []) () = [ ("aggregate", i 1); ("pipeline", l [ d [ ("$listLocalSessions", d users) ] ]); ("cursor", d []) ] in
      let of_ name = [ ("users", l [ d [ ("user", s name); ("db", s "admin") ] ]) ] in
      may "see its own sessions" reader (sessions ());
      may "by its name too" reader (sessions ~users:(of_ "reader") ());
      may_not reader (sessions ~users:(of_ "ada") ());
      may_not reader (sessions ~users:[ ("allUsers", yes) ] ());
      may "see those of others" ada (sessions ~users:(of_ "reader") ());
      (* the result of another *)
      ignore (run ada insert);
      let id = cursor (run ada [ ("find", s "c"); ("batchSize", i 1) ]) in
      refused 43 (fun () -> run reader [ ("getMore", id); ("collection", s "c") ]);
      let denied = List.filter_map (fun (e : Event.t) -> match e.what with Denied { command; _ } when e.user = Some "reader@admin" -> Some command | _ -> None) !(server.events) in
      check_eq "all that was refused is told" ~show:string_of_int ~expected:17 ~got:(List.length denied))

let%test_unit "who has not logged in" =
  with_server ~users (fun server ->
      let stranger = server.connect () in
      let run = Client.run stranger ~db:"shop" in
      ignore (run ping);
      List.iter (fun command -> refused 13 (fun () -> run command)) [ insert; count; [ ("serverStatus", i 1) ]; [ ("listDatabases", i 1) ] ];
      refused 59 (fun () -> run [ ("nonsense", i 1) ]);
      List.iter (fun login -> refused 18 (fun () -> server.connect ~login ())) [ ("ada", "wrong"); ("nobody", "x"); ("", "") ];
      let failed = List.filter (fun (e : Event.t) -> e.what = Login_failed) !(server.events) in
      check_eq "is told of" ~show:(String.concat " ") ~expected:[ "@admin"; "nobody@admin"; "ada@admin" ] ~got:(List.map (fun (e : Event.t) -> Option.get e.user) failed);
      let large = d [ ("x", s (String.make 100_000 'x')) ] in
      check "cannot send much" (Option.is_some (raised (fun () -> run [ ("ping", large) ]))))
