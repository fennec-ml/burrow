(* An index on [$**], as commands show it. What stands here was said by a mongod 8.3 of the same documents. *)

open Support

let docs =
  [ d [ ("_id", i 1); ("a", d [ ("b", i 1); ("c", i 2) ]); ("t", i 1) ]; d [ ("_id", i 2); ("a", d [ ("b", d [ ("x", i 1); ("y", i 2) ]) ]); ("t", i 1) ];
    d [ ("_id", i 3); ("a", d [ ("b", l [ i 1; i 2; i 3 ]) ]); ("t", i 2) ]; d [ ("_id", i 4); ("a", i 7); ("t", i 2) ]; d [ ("_id", i 5); ("t", i 1) ];
    d [ ("_id", i 6); ("a", d [ ("b", d []) ]); ("t", i 3) ] ]

let op name v = d [ (name, v) ]
let there = op "$exists" yes
let make ?(on = "c") run key more = run [ ("createIndexes", s on); ("indexes", l [ d ([ ("key", d key); ("name", s "w") ] @ more) ]) ]

let with_index key f =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      ignore (make run key []);
      f run)

let shows run what expected command = Test_explain.shows run what expected command
let find q = [ ("find", s "c"); ("filter", d q) ]

let%test_unit "one path of many" =
  with_index [ ("$**", i 1) ] (fun run ->
      let shows what expected command = shows run what expected command in
      let by bounds keys = Printf.sprintf {|IXSCAN w %s %d keys|} bounds keys in
      let a_b = {|"["a.b", "a.b"]"|} and below = {|"["a.b.", "a.b/")"|} in
      shows "a value" (Printf.sprintf "FETCH 2 docs (%s)" (by (a_b ^ {| "[1, 1]"|}) 2)) (find [ ("a.b", i 1) ]);
      shows "a range" (Printf.sprintf "FETCH 2 docs (%s)" (by (a_b ^ {| "[1, inf]"|}) 4)) (find [ ("a.b", op "$gte" (i 1)) ]);
      shows "an empty object" (Printf.sprintf "FETCH 1 docs (%s)" (by (a_b ^ {| "[{}, {}]"|}) 1)) (find [ ("a.b", d []) ]);
      shows "whatever is there" (Printf.sprintf "FETCH 4 docs (%s)" (by (a_b ^ " " ^ below ^ {| "[MinKey, MaxKey]"|}) 7)) (find [ ("a.b", there) ]);
      shows "the one with the fewest, and the other asked of the document" {|FETCH {t: {$eq: 1}} 2 docs (IXSCAN w "["a.b", "a.b"]" "[1, 1]" 2 keys)|}
        (find [ ("t", i 1); ("a.b", i 1) ]);
      shows "what is not there is in no index" {|COLLSCAN {a.b: {$eq: null}} 6 docs|} (find [ ("a.b", Null) ]);
      shows "nor is what is in an object as a whole" {|COLLSCAN {a: {$eq: {b: 1, c: 2}}} 6 docs|} (find [ ("a", d [ ("b", i 1); ("c", i 2) ]) ]);
      shows "in its order" {|FETCH 6 docs (IXSCAN w "["t", "t"]" "[inf, 1]" 6 keys)|} (find [ ("t", op "$gte" (i 1)) ] @ [ ("sort", d [ ("t", i (-1)) ]) ]);
      shows "an array has several places in it" {|SORT simple (FETCH 2 docs (IXSCAN w "["a.b", "a.b"]" "[1, inf]" 4 keys))|}
        (find [ ("a.b", op "$gte" (i 1)) ] @ [ ("sort", d [ ("a.b", i 1) ]) ]);
      shows "counted by the entries" "COUNT 2 counted (COUNT_SCAN w 2 keys)" [ ("count", s "c"); ("query", d [ ("a.b", i 1) ]) ];
      shows "and those with several of them once" (Printf.sprintf "COUNT 4 counted (%s)" (by (a_b ^ " " ^ below ^ {| "[MinKey, MaxKey]"|}) 7))
        [ ("count", s "c"); ("query", d [ ("a.b", there) ]) ];
      let counted = Test_explain.explained run [ ("count", s "c"); ("query", d [ ("a.b", there) ]) ] in
      is "so many were found" "executionStats.executionStages.inputStage.nReturned" (i 4) counted;
      is "and so many again" "executionStats.executionStages.inputStage.dupsDropped" (i 3) counted;
      let of_array = Test_explain.explained run (find [ ("a.b", i 1) ]) and of_none = Test_explain.explained run (find [ ("t", i 1) ]) in
      let scan = "queryPlanner.winningPlan.inputStage." in
      is "its keys" (scan ^ "keyPattern") (d [ ("$_path", i 1); ("a.b", i 1) ]) of_array;
      is "arrays are known of each path" (scan ^ "multiKeyPaths") (d [ ("$_path", l []); ("a.b", l [ s "a.b" ]) ]) of_array;
      is "and of another" (scan ^ "isMultiKey") no of_none)

let%test_unit "with fields of its own" =
  with_index [ ("t", i 1); ("a.$**", i 1) ] (fun run ->
      let shows what expected command = shows run what expected command in
      shows "both" {|FETCH 1 docs (IXSCAN w "[1, 1]" "["a.b", "a.b"]" "[1, 1]" 1 keys)|} (find [ ("t", i 1); ("a.b", i 1) ]);
      shows "the first alone" {|FETCH 3 docs (IXSCAN w "[1, 1]" "[MinKey, MaxKey]" 5 keys)|} (find [ ("t", i 1) ]);
      shows "the path alone" {|COLLSCAN {a.b: {$eq: 1}} 6 docs|} (find [ ("a.b", i 1) ]);
      is "no arrays beside the paths" "writeErrors.0.code" (i 7246301) (run [ ("insert", s "c"); ("documents", l [ d [ ("t", l [ i 1 ]); ("a", i 1) ] ]) ]));
  with_index [ ("a.$**", i (-1)); ("t", i 1) ] (fun run ->
      shows run "a value and what stands behind it" {|FETCH 1 docs (IXSCAN w "["a.b", "a.b"]" "[1, 1]" "[1, 1]" 1 keys)|} (find [ ("a.b", i 1); ("t", i 1) ]);
      shows run "from the largest" {|FETCH 2 docs (IXSCAN w "["a.b", "a.b"]" "[inf, 1]" "[MinKey, MaxKey]" 4 keys)|} (find [ ("a.b", op "$gte" (i 1)) ]))

let%test_unit "one that somebody insists on" =
  with_index [ ("$**", i 1) ] (fun run ->
      let hint = ("hint", s "w") in
      is "finds" "cursor.firstBatch.0._id" (i 4) (run (find [ ("a", i 7) ] @ [ hint ]));
      is "by its keys" "n" (i 2) (run [ ("count", s "c"); ("query", d [ ("a.b", i 1) ]); ("hint", d [ ("$**", i 1) ]) ]);
      let says what command =
        let got = try ignore (run command); "nothing" with Query.Refused.Refused (code, why) -> Printf.sprintf "%d %s" code why in
        fun expected -> check_eq what ~show:Fun.id ~expected ~got
      in
      let one = "291 $hint: refusing to build whole-index solution, because it's a wildcard index" and others = "291 No query solutions" in
      says "a value that it does not know" (find [ ("a.b", Null) ] @ [ hint ]) one;
      says "everything" (find [] @ [ hint ]) others;
      says "two that it does not know" (find [ ("a.b", Null); ("a.c", Null) ] @ [ hint ]) others;
      says "an order alone" (find [] @ [ hint; ("sort", d [ ("a.b", i 1) ]) ]) others;
      says "a count" [ ("count", s "c"); ("query", d [ ("a.b", Null) ]); hint ] one;
      says "different values" [ ("distinct", s "c"); ("key", s "a.b"); ("query", d [ ("a.b", Null) ]); hint ] one;
      says "a pipeline" [ ("aggregate", s "c"); ("pipeline", l [ op "$match" (d [ ("a.b", Null) ]) ]); ("cursor", d []); hint ] one;
      let shown = ("hint", d [ ("$_path", i 1); ("a.b", i 1) ]) in
      says "the keys that explain shows" (find [ ("a.b", i 1) ] @ [ shown ]) "2 hint provided does not correspond to an existing index")

let%test_unit "what is told of it" =
  with_index [ ("$**", i 1) ] (fun run ->
      let validated = run [ ("validate", s "c") ] in
      is "valid" "valid" yes validated;
      (* one for each value of a path, and one that says that there is an array *)
      is "its keys" "keysPerIndex.w" (i 16) validated;
      is "arrays" "indexDetails.w.isMultikey" yes validated;
      ignore (run (find [ ("a.b", i 1) ]));
      let used = run [ ("aggregate", s "c"); ("pipeline", l [ op "$indexStats" (d []) ]); ("cursor", d []) ] in
      let of_it = List.find (fun index -> Bson.get_string index "name" = Some "w") (batch used) in
      is "how often it was used" "accesses.ops" (Bson.Int64 1L) of_it;
      is "with the keys that it was made with" "key" (d [ ("$**", i 1) ]) of_it;
      let keys q = l (batch (run (find q @ [ ("returnKey", yes) ]))) in
      check_eq "a key" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l [ d [ ("$_path", s "a"); ("a", i 7) ] ]) ~got:(keys [ ("a", i 7) ]));
  with_index [ ("t", i 1); ("a.$**", i 1) ] (fun run ->
      let keys q = l (batch (run (find q @ [ ("returnKey", yes) ]))) in
      check_eq "with a field before it" ~show:Bson.to_string ~equal:Bson.equal ~expected:(l [ d [ ("t", i 1); ("$_path", s "a.c"); ("a.c", i 2) ] ])
        ~got:(keys [ ("t", i 1); ("a.c", i 2) ]))

let%test_unit "of a time series" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "ts"); ("timeseries", d [ ("timeField", s "t"); ("metaField", s "m") ]) ]);
      let at n = Bson.Date (Int64.of_int (1_700_000_000_000 + (n * 1000))) in
      let meta n = if n mod 3 = 0 then d [ ("a", i n) ] else if n mod 3 = 1 then s (Printf.sprintf "m%d" n) else d [ ("a", l [ i n ]) ] in
      ignore (run [ ("insert", s "ts"); ("documents", l (List.init 6 (fun n -> d [ ("_id", i n); ("t", at n); ("m", meta n); ("x", i n) ]))) ]);
      List.iter (fun path -> refused 7246201 (fun () -> make ~on:"ts" run [ (path, i 1) ] [])) [ "$**"; "x.$**"; "t.$**" ];
      ignore (make ~on:"ts" run [ ("m.$**", i 1) ] []);
      let found what expected q =
        let command = [ ("find", s "ts"); ("filter", d q); ("sort", d [ ("_id", i 1) ]) ] in
        check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected:(l (List.map i expected)) ~got:(ids (run command));
        check (what ^ ", by the index") (contains (Bson.to_string (Test_explain.explained run command)) "$_path")
      in
      found "a value" [ 3 ] [ ("m.a", i 3) ];
      found "whatever is there" [ 0; 2; 3; 5 ] [ ("m.a", there) ];
      found "the largest" [ 5 ] [ ("m.a", op "$gte" (i 4)) ])
