(* From the first line of its log to its exit code, as those see it who start a mongod. *)

open Started

let some_docs = [ d [ ("_id", i 1) ]; d [ ("_id", i 2) ] ]

let%test_unit "it says what it is" =
  let code, said = outcome [ "--version" ] in
  check_eq "the version" ~expected:0 ~got:code;
  check "as mongod does" (String.starts_with ~prefix:"db version v" said);
  let code, said = outcome [ "--help" ] in
  check_eq "help" ~expected:0 ~got:code;
  says "it names the options" "--dbpath DIR" said

let%test_unit "it starts, answers, ends, and has kept everything" =
  let dir = directory () and pid_file = Filename.concat (directory ()) "pid" in
  serving [ "--dbpath"; dir; "--pidfilepath"; pid_file ] (fun t port ->
      check_eq "its number" ~expected:(string_of_int t.pid ^ "\n") ~got:(read pid_file);
      with_client port (fun ask ->
          is "written" (i 2) (get "n" (insert ask "shop" some_docs));
          is "it has its options" (s dir) (get "parsed.storage.dbPath" (ask "admin" [ ("getCmdLineOpts", i 1) ]));
          (* these are libraries that not every program has *)
          let by_text = d [ ("key", d [ ("a", s "text") ]); ("name", s "text") ] in
          is "it can search texts" (i 2) (get "numIndexesAfter" (ask "shop" [ ("createIndexes", s "c"); ("indexes", Array [ by_text ]) ]));
          is "and run functions" (i 1) (get "n" (ask "shop" [ ("count", s "c"); ("query", d [ ("$where", s "this._id === 2") ]) ])));
      ends_well t;
      List.iter (fun (id, what) -> check what (logged (said t) id <> None)) [ (23377, "the signal"); (20565, "the end"); (23138, "the exit code") ]);
  check_eq "nobody has the directory" ~expected:"" ~got:(read (Filename.concat dir "mongod.lock"));
  serving [ "--dbpath"; dir ] (fun t port ->
      check "nothing was wrong" (logged (said t) 22271 = None);
      with_client port (fun ask -> is "it is all there" (i 2) (count ask "shop")))

let%test_unit "killed, it loses nothing that it said is on the disk" =
  let dir = directory () in
  serving [ "--dbpath"; dir ] (fun t port ->
      with_client port (fun ask -> ignore (insert ask "shop" some_docs ~concern:[ ("j", Bson.bool true) ]));
      signal t Sys.sigkill;
      ignore (code t));
  serving [ "--dbpath"; dir ] (fun t port ->
      check "it says that it was" (logged (said t) 22271 <> None);
      with_client port (fun ask -> is "all there" (i 2) (count ask "shop")))

let%test_unit "in memory" =
  let temporary = directory () in
  let there () = Array.length (Sys.readdir temporary) in
  let memory f = serving ~env:[ ("TMPDIR", temporary) ] [ "--memory" ] f in
  memory (fun t port ->
      with_client port (fun ask -> ignore (insert ask "shop" some_docs));
      check_eq "it has a directory" ~expected:1 ~got:(there ());
      ends_well t);
  check_eq "that goes with it" ~expected:0 ~got:(there ());
  memory (fun t port ->
      with_client port (fun ask -> is "nothing is left" (i 0) (count ask "shop"));
      signal t Sys.sigint;
      signal t Sys.sigint;
      ignore (code t));
  check_eq "also if it is told twice" ~expected:0 ~got:(there ())

let%test_unit "what the first client asks for, before there is a database" =
  serving [ "--memory" ] @@ fun _ port ->
  with_client port @@ fun ask ->
  let date = {|{"$dateToString": {"date": {"$toDate": {"$numberLong": "0"}}, "timezone": "Europe/Berlin", "format": "%H"}}|} in
  let hour = d [ ("$project", d [ ("_id", Ejson.of_string date) ]) ] in
  let documents = d [ ("$documents", Bson.array [ d [] ]) ] in
  is "a time zone" (s "01")
    (match get "cursor.firstBatch" (ask "new" [ ("aggregate", i 1); ("pipeline", Bson.array [ documents; hour ]); ("cursor", d []) ]) with
     | Array [ doc ] -> get "_id" doc
     | v -> v);
  is "letters" (i 0) (get "n" (ask "new" [ ("count", s "c"); ("query", d [ ("a", d [ ("$regex", s "\\p{L}") ]) ]) ]));
  is "a collation" (Bson.Float 1.) (get "ok" (ask "new" [ ("create", s "c"); ("collation", d [ ("locale", s "de") ]) ]))

let%test_unit "without functions in JavaScript" =
  serving [ "--memory"; "--noscripting" ] @@ fun _ port ->
  with_client port @@ fun ask ->
  is "it has the option" (Bson.bool false) (get "parsed.security.javascriptEnabled" (ask "admin" [ ("getCmdLineOpts", i 1) ]));
  is "and no engine" (s "none") (get "javascriptEngine" (ask "admin" [ ("buildInfo", i 1) ]));
  refused 6108304 (fun () -> ask "shop" [ ("count", s "c"); ("query", d [ ("$where", s "true") ]) ])

let%test_unit "the command shutdown" =
  serving [ "--memory" ] (fun t port ->
      with_client port (fun ask -> try ignore (ask "admin" [ ("shutdown", i 1) ]) with End_of_file | Eio.Io _ -> ());
      check_eq "ends it well" ~expected:0 ~got:(code t))

let%test_unit "what cannot be" =
  let fails what expected ~because args =
    let code, said = outcome args in
    check_eq what ~expected ~got:code;
    says what because said
  in
  fails "an unknown option" 2 ~because:"unrecognised option '--prot'" [ "--prot" ];
  fails "an option for another server" 1 ~because:"sharded cluster" [ "--shardsvr"; "--memory" ];
  fails "no directory" 100 ~because:"NonExistentPath" [ "--dbpath"; "/there/is/none" ];
  let mongodb = directory () in
  write (Filename.concat mongodb "WiredTiger.wt") "";
  fails "the files of a MongoDB" 100 ~because:"mongorestore" [ "--dbpath"; mongodb ];
  let dir = directory () in
  serving [ "--dbpath"; dir ] (fun _ port ->
      fails "a directory that another has" 100 ~because:"DBPathInUse" [ "--dbpath"; dir; "--port"; "0"; "--nounixsocket" ];
      fails "a port that another has" 48 ~because:"ddress already in use" [ "--memory"; "--port"; string_of_int port; "--nounixsocket" ])

let%test_unit "a database that cannot be opened is told at once, and the others are there" =
  let dir = directory () in
  let odd = Filename.concat dir "odd" in
  Unix.mkdir odd 0o700;
  write (Filename.concat odd "data.mdb") "somebody else's";
  serving [ "--dbpath"; dir ] (fun t port ->
      with_client port (fun ask ->
          is "written" (i 2) (get "n" (insert ask "shop" some_docs));
          ignore (await_line t 8);
          let told = Bson.to_string (get "log" (ask "admin" [ ("getLog", s "startupWarnings") ])) in
          says "who logs in hears of it" "The database odd cannot be opened: " told);
      says "and who reads the log" (Filename.concat (Unix.realpath odd) "data.mdb is no database of Burrow") (said t))

let%test_unit "in the background" =
  need_ports ();
  let dir = directory () and there = directory () in
  let log = Filename.concat there "log" in
  let code, said = outcome [ "--dbpath"; dir; "--port"; "0"; "--unixSocketPrefix"; there; "--logpath"; log; "--fork" ] in
  let shutdown () = outcome [ "--dbpath"; dir; "--shutdown" ] in
  Fun.protect ~finally:(fun () -> ignore (shutdown ())) (fun () ->
      check_eq said ~expected:0 ~got:code;
      says "who has started it" "child process started successfully, parent exiting" said;
      check "it can be reached at once" (logged (read log) 23016 <> None);
      let code, said = shutdown () in
      check_eq "it is ended by its directory" ~expected:0 ~got:code;
      says "that says which" "killing process with pid: " said;
      check "it has come to its end" (logged (read log) 23138 <> None));
  let code, said = shutdown () in
  check_eq "there is none any more" ~expected:1 ~got:code;
  says "and that is said" "There doesn't seem to be a server running" said

let%test_unit "on a terminal it says in plain words where it is, and how it ends" =
  need_ports ();
  if not (Sys.file_exists script) then skip "needs script";
  let t = start ~terminal:true [ "--memory"; "--port"; "0"; "--nounixsocket" ] in
  Fun.protect ~finally:(fun () -> signal t Sys.sigkill; ignore (code t)) (fun () ->
      until t "it is there" (fun () -> if contains "Ctrl-C ends it." (said t) then Some () else None);
      says "what to type" "mongosh mongodb://127.0.0.1:" (said t);
      check "nothing for programs" (entries (said t) = []));
  serving [ "--memory" ] (fun _ port ->
      let t = start ~terminal:true [ "--memory"; "--port"; string_of_int port; "--nounixsocket" ] in
      ignore (code t);
      says "what to do about a port that is taken" "take another port with --port" (said t));
  let t = start ~terminal:true [ "--memory"; "--auth"; "--port"; "0"; "--nounixsocket" ] in
  Fun.protect ~finally:(fun () -> signal t Sys.sigkill; ignore (code t)) (fun () ->
      until t "it is there" (fun () -> if contains "Ctrl-C ends it." (said t) then Some () else None);
      says "how to make the first user" "db.createUser(" (said t))

let%test_unit "whether it answers" =
  need_ports ();
  let there = directory () in
  let t = start [ "--memory"; "--port"; "0"; "--unixSocketPrefix"; there ] in
  Fun.protect ~finally:(fun () -> signal t Sys.sigkill; ignore (code t)) (fun () ->
      let port = string_of_int (port t) in
      let ping () = outcome [ "ping"; "--port"; port; "--unixSocketPrefix"; there ] in
      let socket = Filename.concat there ("mongodb-" ^ port ^ ".sock") in
      check "its socket is for nobody else" ((Unix.stat socket).st_perm = 0o700);
      check_eq "it does" ~expected:(0, "it answers\n") ~got:(ping ());
      ends_well t;
      check "its socket is gone" (not (Sys.file_exists socket));
      let code, said = ping () in
      check_eq "it does not" ~expected:1 ~got:code;
      says "and why" "Connection refused" said)

let%test_unit "its log in a file" =
  need_ports ();
  let there = directory () in
  let log = Filename.concat there "log" in
  let files () = List.sort compare (Array.to_list (Sys.readdir there)) in
  write log "of another one\n";
  let t = start [ "--memory"; "--port"; "0"; "--nounixsocket"; "--logpath"; log ] in
  Fun.protect ~finally:(fun () -> signal t Sys.sigkill; ignore (code t)) (fun () ->
      ignore (port ~log t);
      check_eq "the older one has another name" ~expected:2 ~got:(List.length (files ()));
      signal t Sys.sigusr1;
      until t "a third one" (fun () -> if List.length (files ()) = 3 && Sys.file_exists log then Some () else None);
      signal t Sys.sigusr1;
      until t "a fourth one, though it is still the same second" (fun () -> if List.length (files ()) = 4 then Some () else None);
      signal t Sys.sigterm;
      let said = await_line ~log t 23138 in
      check "each line is a document" (List.for_all (fun line -> line = "" || Ejson.of_string_opt line <> None) (String.split_on_char '\n' said)))

let%test_unit "a replica set of one" =
  serving [ "--memory"; "--replSet"; "rs0" ] (fun t port ->
      with_client port (fun ask ->
          refused 94 (fun () -> ask "admin" [ ("replSetGetStatus", i 1) ]);
          ignore (ask "admin" [ ("replSetInitiate", d []) ]);
          says "programs wait for this" "Transition to primary complete; database writes are now permitted" (await_line t 21331);
          let hello = ask "admin" [ ("hello", i 1) ] in
          is "its name" (s "rs0") (get "setName" hello);
          is "it can be written to" (Bson.bool true) (get "isWritablePrimary" hello)))

(* Four fifths of them are for connections, and the databases have what is left. In the end that is none, one or two. *)
let%test_unit "when it may not have more files open it goes on, and says nothing that is not so" =
  [ 120; 121; 122 ] |> List.iter @@ fun files ->
  serving ~files [ "--memory"; "--replSet"; "rs0" ] (fun t port ->
      with_client port (fun ask ->
          ignore (ask "admin" [ ("replSetInitiate", d []) ]);
          ignore (await_line t 21331);
          ignore (insert ask "shop" some_docs);
          let other _ = let socket = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in Unix.connect socket (ADDR_INET (Unix.inet_addr_loopback, port)); socket in
          let others = List.init 100 other in
          let available () = get "connections.available" (ask "admin" [ ("serverStatus", i 1) ]) in
          until t "it takes no more connections" (fun () -> if available () = i 0 then Some () else None);
          let rec fill n = match insert ask (Printf.sprintf "shop%d" n) some_docs with _ -> fill (n + 1) | exception Query.Refused.Refused (264, _) -> n in
          let made = fill 0 in
          let has name database = Bson.get database "name" = Some (s name) in
          (match get "databases" (ask "admin" [ ("listDatabases", i 1) ]) with
           | Array all -> check "all of them" (List.for_all (fun n -> List.exists (has (Printf.sprintf "shop%d" n)) all) (List.init made Fun.id))
           | _ -> fail "it lists no databases"
           | exception Query.Refused.Refused _ -> ());
          (* it wants to hear of what other processes write, and there is no file for that *)
          let stream = ask "shop" [ ("aggregate", s "c"); ("pipeline", Array [ d [ ("$changeStream", d []) ] ]); ("cursor", d []) ] in
          let next () = get "cursor.nextBatch" (ask "shop" [ ("getMore", get "cursor.id" stream); ("collection", s "c"); ("maxTimeMS", i 100) ]) in
          is "nothing yet" (Array []) (next ());
          ignore (insert ask "shop" [ d [ ("_id", i 3) ] ]);
          until t "the stream tells it" (fun () -> match next () with Array (_ :: _) -> Some () | _ -> None);
          List.iter Unix.close others;
          until t "there is room again" (fun () -> match insert ask "another" some_docs with _ -> Some () | exception Query.Refused.Refused (264, _) -> None));
      ends_well t)

let%test_unit "a database that is dropped gives its room back" =
  let dir = directory () in
  let there () = Sys.file_exists (Filename.concat dir "shop") in
  serving [ "--dbpath"; dir ] (fun _ port ->
      with_client port (fun ask ->
          ignore (insert ask "shop" some_docs);
          check "it has a directory" (there ());
          ignore (ask "shop" [ ("dropDatabase", i 1) ]);
          check "it is gone" (not (there ()));
          ignore (insert ask "shop" some_docs);
          is "it can come again" (i 2) (count ask "shop")))
