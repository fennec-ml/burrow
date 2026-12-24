(* Commands that are wrong in one place, and the number that a mongod 8.3 answers them with. *)

open Support

let code server ~db cmd = match Bson.get (Client.ask (server.connect ()) ~db cmd) "code" with Some (Int code) -> code | _ -> 0

let all_refused ?(db = "t") cases =
  with_server ~replica_set:(Burrow_server.replica_set "rs0") (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 3 (fun n -> d [ ("_id", i n); ("a", i n) ]))) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a_1"); ("expireAfterSeconds", i 5) ] ]) ]);
      List.iter (fun (expected, cmd) -> check_eq (Bson.to_string (d cmd)) ~show:string_of_int ~expected ~got:(code server ~db cmd)) cases;
      is "and nothing is changed" "n" (i 3) (run [ ("count", s "c") ]))

let find more = ("find", s "c") :: more
let long n = Bson.Int64 n
let nan = Bson.Float Float.nan

let%test_unit "fields that are not there, not known, or of another kind" =
  all_refused
    [ (40414, [ ("getMore", Null); ("collection", s "c") ]); (14, [ ("getMore", i 1); ("collection", s "c") ]); (40414, [ ("getMore", long 1L) ]);
      (40414, [ ("explain", Null) ]); (14, [ ("explain", i 1) ]); (40415, find [ ("nope", i 1) ]); (14, find [ ("filter", i 1) ]); (14, find [ ("sort", l []) ]);
      (14, [ ("dataSize", i 1) ]); (14, [ ("profile", s "x") ]); (40414, [ ("delete", s "c"); ("deletes", l [ d [ ("q", d []) ] ]) ]);
      (14, [ ("update", s "c"); ("updates", l [ d [ ("q", d []); ("u", d []); ("arrayFilters", l [ i 1 ]) ] ]) ]);
      (14, [ ("update", s "c"); ("updates", l [ d [ ("q", d []); ("u", l [ i 1 ]) ] ]) ]); (40415, [ ("delete", s "c"); ("deletes", l [ d [ ("nope", i 1) ] ]) ]) ]

let%test_unit "the time of a set, as somebody else says it is" =
  let at t = Bson.Timestamp { t; i = 1 } and signature more = ("signature", d more) and hash = ("hash", Bson.Binary { subtype = 0; data = String.make 20 '\000' }) in
  let a_day = 86400 and now = int_of_float (Unix.gettimeofday ()) in
  let time v = find [ ("$clusterTime", v) ] in
  all_refused
    [ (14, time (i 5)); (40414, time (d [])); (14, time (d [ ("clusterTime", d []) ])); (0, time (d [ ("clusterTime", at 5); ("more", i 1) ]));
      (0, time (d [ ("clusterTime", at (now + (300 * a_day))); signature [ hash; ("keyId", long 0L) ] ])); (205, time (d [ ("clusterTime", at (now + (400 * a_day))) ]));
      (40414, time (d [ ("clusterTime", at 5); signature [ hash ] ])); (14, time (d [ ("clusterTime", at 5); signature [ ("hash", s "x"); ("keyId", long 0L) ] ])) ];
  let after t more = ("readConcern", d (("afterClusterTime", at t) :: more)) and level name = ("level", s name) in
  all_refused
    [ (0, find [ after 5 [] ]); (0, find [ after now [ level "majority" ] ]); (72, find [ after 5 [ level "available" ] ]); (72, find [ after 5 [ level "linearizable" ] ]);
      (72, find [ ("readConcern", d [ ("afterClusterTime", Timestamp { t = 0; i = 0 }) ]) ]); (72, find [ after (now + 60) [] ]);
      (0, find [ after (now + 60) []; ("$clusterTime", d [ ("clusterTime", at (now + 60)) ]) ]) ]

let%test_unit "numbers out of their range" =
  all_refused
    [ (2, [ ("getMore", long 1L); ("collection", s "c"); ("maxTimeMS", long Int64.max_int) ]); (9, [ ("getMore", long 1L); ("collection", s "c"); ("maxTimeMS", nan) ]);
      (9, [ ("getMore", long 1L); ("collection", s "c"); ("maxTimeMS", Float 1.5) ]); (43, [ ("getMore", long 1L); ("collection", s "c"); ("maxTimeMS", i 5) ]);
      (2, [ ("count", s "c"); ("limit", long Int64.min_int) ]); (9, [ ("count", s "c"); ("limit", nan) ]); (9, [ ("count", s "c"); ("limit", Float 1.5) ]);
      (2, find [ ("skip", i (-1)) ]); (2, [ ("dbStats", i 1); ("scale", long Int64.max_int) ]); (2, [ ("aggregate", Float 1.5); ("pipeline", l []); ("cursor", d []) ]) ];
  all_refused ~db:"admin" [ (26823, [ ("killOp", i 1); ("op", long Int64.min_int) ]); (2, [ ("killOp", i 1); ("op", Float 1.5) ]); (0, [ ("killOp", i 1); ("op", i (-5)) ]) ]

let%test_unit "what a find cannot be, and so not be explained" =
  let one = d [ ("a", i 1) ] in
  let wrong = [ (51176, [ ("min", one); ("max", d [ ("b", i 1) ]) ]); (291, [ ("min", one) ]); (51174, [ ("max", one); ("hint", s "_id_") ]); (9, [ ("awaitData", yes) ]); (2, [ ("tailable", yes) ]) ] in
  all_refused (List.concat_map (fun (code, more) -> [ (code, find more); (code, [ ("explain", d (find more)) ]) ]) wrong)

let%test_unit "what is explained is looked at as if it were done" =
  let explain ?(more = []) cmd = (("explain", d cmd) :: more) and concern level = ("readConcern", d [ ("level", s level) ]) in
  let aggregate = [ ("aggregate", s "c"); ("pipeline", l []); ("cursor", d []) ] and concern_of_write = ("writeConcern", d [ ("w", i 1) ]) in
  all_refused
    [ (2, explain (find [ ("maxTimeMS", i (-1)) ])); (2, explain (find [ concern "nope" ])); (0, explain (find [ concern "snapshot"; concern_of_write ]));
      (0, explain (find []) ~more:[ concern "majority" ]); (0, explain (find []) ~more:[ concern "snapshot" ]); (72, explain (find []) ~more:[ concern_of_write ]);
      (9, explain (aggregate @ [ concern_of_write ])); (9, aggregate @ [ ("explain", yes); concern_of_write ]);
      (2, explain (find [ ("$readPreference", d [ ("mode", s "nope") ]) ])) ]

let%test_unit "what is wrong is named as MongoDB does it" =
  with_client (fun _ run ->
      let told text cmd = match run cmd with _ -> check text false | exception Refused.Refused (_, got) -> check_eq "why" ~show:Fun.id ~expected:text ~got in
      told "Cannot do exclusion on field b in inclusion projection" (find [ ("projection", d [ ("a", i 1); ("b", i 0) ]) ]);
      told "Cannot do inclusion on field c in exclusion projection" (find [ ("projection", d [ ("a", i 0); ("b", d [ ("c", i 1) ]) ]) ]);
      told "BSON field 'maxTimeMS' value must be >= 0, actual value '-1'" (find [ ("maxTimeMS", i (-1)) ]))

let%test_unit "what is near, where there is no index or not even a collection" =
  let here = d [ ("type", s "Point"); ("coordinates", l [ i 1; i 1 ]) ] in
  let near = d [ ("p", d [ ("$near", here) ]) ] in
  let search name more = [ ("aggregate", s name); ("pipeline", l [ d [ ("$geoNear", d (("near", here) :: ("distanceField", s "far") :: more)) ] ]); ("cursor", d []) ] in
  let key = [ ("key", s "p") ] in
  all_refused
    [ (291, find [ ("filter", near) ]); (291, [ ("count", s "c"); ("query", near) ]); (27, search "c" []); (291, search "c" key); (0, [ ("find", s "nope"); ("filter", near) ]);
      (0, [ ("count", s "nope"); ("query", near) ]); (0, [ ("distinct", s "nope"); ("key", s "a"); ("query", near) ]); (26, search "nope" []); (26, search "nope" key);
      (26, [ ("explain", d (search "nope" key)) ]) ]

let%test_unit "names" =
  let distinct key = [ ("distinct", s "c"); ("key", s key); ("query", d [ ("b", d [ ("$exists", yes) ]) ]) ] in
  all_refused
    [ (73, [ ("find", s "") ]); (73, [ ("find", s ".x") ]); (73, [ ("find", s "a\000") ]); (73, [ ("find", i 1) ]); (207, [ ("find", Binary { subtype = 4; data = "" }) ]);
      (0, [ ("find", Symbol "c") ]); (0, [ ("count", s "$x") ]); (0, [ ("aggregate", s "$x"); ("pipeline", l []); ("cursor", d []) ]); (26, [ ("listIndexes", s "$x") ]);
      (26, [ ("dropIndexes", s "$x"); ("index", s "*") ]); (0, [ ("drop", s "$x") ]); (73, [ ("insert", s "$x"); ("documents", l [ d [] ]) ]); (73, [ ("create", s "$x") ]);
      (73, [ ("insert", s "system.x"); ("documents", l [ d [] ]) ]); (73, [ ("createIndexes", s "$x"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a") ] ]) ]);
      (20, [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$out", s "$x") ] ]); ("cursor", d []) ]); (73, [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$merge", s "$x") ] ]); ("cursor", d []) ]);
      (40352, distinct ""); (16410, distinct "$a") ]

let%test_unit "what is null in a list is not there" =
  all_refused
    [ (16, [ ("insert", s "c"); ("documents", l [ Null ]) ]); (16, [ ("update", s "c"); ("updates", l [ Null ]) ]); (16, [ ("delete", s "c"); ("deletes", l [ Null ]) ]);
      (2, [ ("createIndexes", s "c"); ("indexes", l [ Null ]) ]); (0, [ ("killCursors", s "c"); ("cursors", l [ Null ]) ]); (0, [ ("endSessions", l [ Null ]) ]);
      (0, [ ("delete", s "c"); ("deletes", l [ Null; d [ ("q", d [ ("a", i 9) ]); ("limit", i 0) ] ]) ]) ];
  all_refused ~db:"admin" [ (16, [ ("bulkWrite", i 1); ("ops", l [ Null ]); ("nsInfo", l [ d [ ("ns", s "t.c") ] ]) ]) ]

let%test_unit "collections and indexes" =
  let index more = [ ("collMod", s "c"); ("index", d more) ] and with_locale locale = find [ ("collation", d [ ("locale", locale) ]) ] in
  let make ?(on = "a") more = [ ("createIndexes", s "c"); ("indexes", l [ d (("key", d [ (on, i 1) ]) :: more) ]) ] in
  all_refused
    [ (72, index []); (72, index [ ("name", s "x") ]); (72, index [ ("name", s "a_1"); ("expireAfterSeconds", i (-1)) ]); (27, index [ ("name", s "x"); ("expireAfterSeconds", i 1) ]);
      (0, index [ ("name", s "a_1"); ("expireAfterSeconds", i 1_000_000) ]); (72, index [ ("name", s "a_1"); ("unique", yes) ]); (2, index [ ("name", s "_id_"); ("hidden", yes) ]); (48, [ ("create", s "c"); ("validator", d [ ("$nope", i 1) ]) ]); (0, [ ("create", s "c") ]);
      (85, make [ ("name", s "a_1") ]); (85, make [ ("name", s "b") ]); (86, make [ ("name", s "a_1"); ("sparse", yes) ]); (0, make [ ("name", s "b"); ("sparse", yes) ]);
      (67, make ~on:"y" [ ("name", s "x"); ("expireAfterSeconds", nan) ]); (197, make [ ("name", s "x"); ("nope", i 1) ]);
      (68, [ ("createIndexes", s "new"); ("indexes", l [ d [ ("key", d [ ("z", i 1) ]); ("name", s "z") ]; d [ ("key", d [ ("z", i 1) ]); ("name", s "z") ] ]) ]);
      (197, [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("_id", i 1) ]); ("name", s "x"); ("expireAfterSeconds", i 1) ] ]) ]);
      (40414, with_locale Null); (2, with_locale (s "")); (0, with_locale (s "simple")); (40415, find [ ("collation", d [ ("nope", i 1) ]) ]);
      (31170, [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$collStats", d [ ("count", d [ ("x", i 1) ]) ]) ] ]); ("cursor", d []) ]) ]

(* a mongod has these *)
let%test_unit "what only Atlas has" =
  let aggregate stage more = (31082, [ ("aggregate", s "c"); ("pipeline", l [ d [ (stage, d []) ] ]); ("cursor", d []) ] @ more) in
  all_refused
    [ (31082, [ ("createSearchIndexes", s "c"); ("indexes", l [ d [ ("definition", d []) ] ]) ]); (31082, [ ("updateSearchIndex", s "c"); ("name", s "x"); ("definition", d []) ]);
      (31082, [ ("dropSearchIndex", s "c"); ("name", s "x") ]); aggregate "$listSearchIndexes" []; aggregate "$search" []; aggregate "$vectorSearch" [];
      (72, snd (aggregate "$listSearchIndexes" [ ("readConcern", d [ ("level", s "snapshot") ]) ])) ]

let%test_unit "what there is not" =
  all_refused
    (List.map (fun cmd -> (72, cmd))
       [ find [ ("collation", d [ ("locale", s "zh@collation=zhuyin") ]) ]; [ ("create", s "x"); ("capped", yes) ] ])

let%test_unit "near a place, where there is no collection or no index" =
  let near name = [ ("find", s name); ("filter", d [ ("p", d [ ("$near", l [ i 1; i 1 ]) ]) ]) ] in
  let geo_near name = [ ("aggregate", s name); ("pipeline", l [ d [ ("$geoNear", d [ ("near", l [ i 1; i 1 ]); ("distanceField", s "far") ]) ] ]); ("cursor", d []) ] in
  all_refused [ (0, near "none"); (291, near "c"); (26, geo_near "none"); (27, geo_near "c") ]

let%test_unit "what cannot be worked out with the variables of a command, before there is a document" =
  let find name e = [ ("find", s name); ("filter", d [ ("$expr", e) ]); ("let", d [ ("zero", i 0) ]) ] and by v = d [ ("$divide", l [ i 1; s v ]) ] in
  all_refused [ (2, find "none" (by "$$zero")); (2, find "c" (d [ ("$cond", l [ no; by "$$zero"; i 1 ]) ])); (0, find "none" (by "$zero")) ]

let%test_unit "how sure a write is to be" =
  let with_ w = [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("a", i 9) ]); ("limit", i 0) ] ]); ("writeConcern", d [ ("w", w) ]) ] in
  all_refused [ (9, with_ nan); (9, with_ (i 51)); (9, with_ (d [])); (9, with_ (d [ ("a", s "x") ])); (9, with_ (s "a\000")); (9, with_ yes); (0, with_ Null); (0, with_ (s "majority")) ]

let%test_unit "what a program says of itself" =
  let driver = ("driver", d [ ("name", s "x"); ("version", s "1") ]) and os = ("os", d [ ("type", s "any") ]) in
  let hello client = [ ("hello", i 1); ("client", client) ] in
  let named name = ("application", d [ ("name", name) ]) in
  all_refused ~db:"admin"
    [ (0, hello (d [ driver; os ])); (0, hello (d [ driver; os; ("other", i 1); named (s "me") ])); (14, hello Null); (14, hello (s "x")); (183, hello (d []));
      (183, hello (d [ driver ])); (183, hello (d [ ("driver", d [ ("name", s "x") ]); os ])); (14, hello (d [ ("driver", i 1); os ])); (14, hello (d [ driver; os; named (i 1) ]));
      (184, hello (d [ driver; os; named (s (String.make 129 'x')) ])); (185, hello (d [ driver; os; ("platform", s (String.make 1100 'x')) ])) ];
  with_server (fun server ->
      let c = server.connect () in
      ignore (Client.run c ~db:"admin" (hello (d [ driver; os ])));
      refused 186 (fun () -> Client.run c ~db:"admin" (hello (d [ driver; os ]))))

let%test_unit "logging in, and who there is" =
  let start more = ("saslStart", i 1) :: more and sha = ("mechanism", s "SCRAM-SHA-256") in
  all_refused ~db:"admin"
    [ (40414, start [ ("payload", s "") ]); (14, start [ ("mechanism", i 1); ("payload", s "") ]); (334, start [ ("mechanism", s "x"); ("payload", s "") ]); (40414, start [ sha ]);
      (2, start [ sha; ("payload", i 1) ]); (10270, start [ sha; ("payload", s "$") ]); (18, start [ sha; ("payload", s "") ]); (40414, [ ("saslContinue", i 1); ("payload", s "") ]);
      (17, [ ("saslContinue", i 1); ("conversationId", i 1); ("payload", s "") ]);
      (2, [ ("usersInfo", i 5) ]); (0, [ ("usersInfo", i 1) ]); (2, [ ("usersInfo", d [ ("user", s "x"); ("db", i 1) ]) ]); (14, [ ("usersInfo", s "x"); ("showPrivileges", s "x") ]);
      (2, [ ("createUser", s "x"); ("pwd", s "x"); ("roles", l [ Null ]) ]);
      (40414, [ ("createRole", s "x"); ("roles", l []); ("privileges", l [ d [ ("resource", d [ ("db", s "t"); ("collection", s "c") ]) ] ]) ]);
      (14, [ ("createRole", s "x"); ("roles", l []); ("privileges", l [ d [ ("resource", d [ ("db", i 1); ("collection", s "c") ]); ("actions", l [ s "find" ]) ] ]) ]) ]

let%test_unit "what was being done when a document got in the way is told" =
  with_client @@ fun _ run ->
  ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 1); ("a", i 1); ("b", i 0) ] ]) ]);
  ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []) ]);
  let quotient = d [ ("$divide", l [ s "$a"; s "$b" ]) ] in
  let query = d [ ("$expr", quotient) ] and wrong = "can't $divide by zero" in
  let says expected command =
    check_raises expected (function Query.Refused.Refused (_, why) -> why = expected || fail why | _ -> false) (fun () -> run command)
  in
  let of_view = "Executor error during aggregate command on namespace: t.v :: caused by :: " ^ wrong in
  says ("Executor error during find command: t.c :: caused by :: " ^ wrong) [ ("find", s "c"); ("filter", query) ];
  says ("Executor error during count command on namespace: t.c :: caused by :: " ^ wrong) [ ("count", s "c"); ("query", query) ];
  says ("Executor error during distinct command on namespace: t.c :: caused by :: " ^ wrong) [ ("distinct", s "c"); ("key", s "a"); ("query", query) ];
  List.iter (says of_view) [ [ ("find", s "v"); ("projection", d [ ("x", quotient) ]) ]; [ ("count", s "v"); ("query", query) ]; [ ("distinct", s "v"); ("key", s "a"); ("query", query) ] ];
  let all_at_once = l [ d [ ("$group", d [ ("_id", Null); ("x", d [ ("$sum", quotient) ]) ]) ] ] in
  says ("Executor error during aggregate command on namespace: t.c :: caused by :: " ^ wrong) [ ("aggregate", s "c"); ("pipeline", all_at_once); ("cursor", d []) ];
  let unknown = d [ ("$nope", i 1) ] in
  let is_plain = function Query.Refused.Refused ((2 | 27), why) -> not (String.starts_with ~prefix:"Executor" why) | _ -> false in
  let without_an_index = d [ ("$text", d [ ("$search", s "tea") ]) ] in
  List.iter
    (fun command -> check_raises "nothing was being done yet" is_plain (fun () -> run command))
    [ [ ("count", s "c"); ("query", unknown) ]; [ ("find", s "c"); ("filter", unknown) ]; [ ("count", s "v"); ("query", unknown) ]; [ ("find", s "c"); ("filter", without_an_index) ] ]

(* The one that is in the way comes long after the first. A mongod would have changed all that are before it. *)
let%test_unit "one change of many is refused as a whole, and those beside it are done" =
  with_client @@ fun _ run ->
  ignore (run [ ("insert", s "c"); ("documents", l (List.init 6000 (fun n -> d [ ("_id", i n); ("n", i (5000 - n)) ]))) ]);
  let many = ("q", d [ ("$expr", d [ ("$gt", l [ d [ ("$divide", l [ i 1; s "$n" ]) ]; i (-2) ]) ]) ]) and one = ("q", d [ ("_id", i 7) ]) in
  let does what statements left query =
    let answer = run (statements @ [ ("ordered", no) ]) in
    List.iter (fun (path, expected) -> is what path (i expected) answer) [ ("n", 1); ("writeErrors.0.index", 0); ("writeErrors.0.code", 2) ];
    is what "writeErrors.1" Null answer;
    is (what ^ ", afterwards") "n" (i left) (run [ ("count", s "c"); ("query", d query) ])
  in
  let change = ("u", d [ ("$set", d [ ("a", i 1) ]) ]) in
  does "changes" [ ("update", s "c"); ("updates", l [ d [ many; change; ("multi", yes) ]; d [ one; change ] ]) ] 1 [ ("a", i 1) ];
  does "removals" [ ("delete", s "c"); ("deletes", l [ d [ many; ("limit", i 0) ]; d [ one; ("limit", i 1) ] ]) ] 5999 []

let%test_unit "why a document could not be merged" =
  with_client @@ fun _ run ->
  let doc id a = d [ ("_id", i id); ("a", i a) ] in
  ignore (run [ ("insert", s "from"); ("documents", l [ doc 1 1 ]) ]);
  ignore (run [ ("insert", s "into"); ("documents", l [ doc 1 5; doc 2 1 ]) ]);
  ignore (run [ ("createIndexes", s "into"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a_1"); ("unique", Bool true) ] ]) ]);
  let says code expected ?(before = []) how =
    let merge = d [ ("$merge", d (("into", s "into") :: how)) ] in
    let expected = "Executor error during aggregate command on namespace: t.from :: caused by :: $merge " ^ expected in
    check_raises expected
      (function Query.Refused.Refused (c, why) -> (c = code && String.starts_with ~prefix:expected why) || fail why | _ -> false)
      (fun () -> run [ ("aggregate", s "from"); ("pipeline", l (before @ [ merge ])); ("cursor", d []) ])
  in
  says 11000 "with whenMatched: fail found an existing document with the same values for the 'on' fields :: caused by :: E11000" [ ("whenMatched", s "fail") ];
  let new_id = [ d [ ("$set", d [ ("_id", i 9) ]) ] ] in
  says 11000 "failed due to a DuplicateKey error :: caused by :: E11000" ~before:new_id [ ("whenMatched", s "fail") ];
  says 11000 "failed due to a DuplicateKey error :: caused by :: Plan executor error during update :: caused by :: E11000" [];
  says 66 "failed to update the matching document, did you attempt to modify the _id or the shard key?" [ ("on", s "a") ]
