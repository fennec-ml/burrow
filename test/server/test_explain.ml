(* How a command is answered, as MongoDB tells it. What stands here was said by a mongod 8.3 of the same documents. *)

open Support

let docs = List.init 40 (fun n -> d [ ("_id", i n); ("n", i (n mod 10)); ("m", i n); ("s", s (Printf.sprintf "x%d" n)); ("t", l [ i n; i (n + 1) ]) ])
let index name keys = d [ ("key", d keys); ("name", s name) ]
let indexes = [ index "n_1" [ ("n", i 1) ]; index "n_1_m_-1" [ ("n", i 1); ("m", i (-1)) ]; index "t_1" [ ("t", i 1) ] ]

(* the stages from the outermost to the scan, with what matters of each: [LIMIT 2 (FETCH 2 docs (IXSCAN n_1 [3, 3] 2 keys))] *)
let rec tree (stage : Bson.t) =
  let says name = match Bson.get stage name with Some (String s) -> [ s ] | Some (Int n) -> [ string_of_int n ] | Some v -> [ Bson.to_string v ] | None -> [] in
  let bounds = match Bson.get stage "indexBounds" with Some (Document l) -> List.concat_map (fun (_, v) -> match v with Bson.Array l -> List.map Bson.to_string l | _ -> []) l | _ -> [] in
  let counted name what = match Bson.get stage name with Some (Int n) -> [ Printf.sprintf "%d %s" n what ] | _ -> [] in
  let inputs = match (Bson.get stage "inputStage", Bson.get_list stage "inputStages") with Some one, _ -> [ one ] | None, Some l -> l | None, None -> [] in
  let own =
    says "stage" @ says "indexName" @ bounds @ says "filter" @ says "limitAmount" @ says "skipAmount" @ says "transformBy" @ says "type"
    @ counted "keysExamined" "keys" @ counted "docsExamined" "docs" @ counted "nCounted" "counted" @ counted "nWouldModify" "modified" @ counted "nWouldDelete" "deleted"
  in
  String.concat " " own ^ if inputs = [] then "" else Printf.sprintf " (%s)" (String.concat ", " (List.map tree inputs))

let explained run command = run [ ("explain", d command); ("verbosity", s "executionStats") ]

let shows run what expected command =
  let answer = explained run command in
  check_eq what ~show:Fun.id ~expected ~got:(tree (get "executionStats.executionStages" answer))

let%test_unit "a find" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l indexes) ]);
      let shows what expected more = shows run what expected (("find", s "c") :: more) in
      let filter q = ("filter", d q) in
      shows "everything" "COLLSCAN 40 docs" [];
      shows "one by its id" "EXPRESS_IXSCAN _id_ 1 keys 1 docs" [ filter [ ("_id", i 3) ] ];
      shows "some by their ids" {|FETCH 4 docs (IXSCAN _id_ "(35, inf]" 4 keys)|} [ filter [ ("_id", d [ ("$gt", i 35) ]) ] ];
      shows "by a value" {|FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys)|} [ filter [ ("n", i 3) ] ];
      shows "and what no index knows" {|FETCH {s: {$eq: "x3"}} 4 docs (IXSCAN n_1 "[3, 3]" 4 keys)|} [ filter [ ("n", i 3); ("s", s "x3") ] ];
      shows "the first two" {|LIMIT 2 (FETCH 2 docs (IXSCAN n_1 "[3, 3]" 2 keys))|} [ filter [ ("n", i 3) ]; ("limit", i 2) ];
      shows "not the first" {|FETCH 3 docs (SKIP 1 (IXSCAN n_1 "[3, 3]" 4 keys))|} [ filter [ ("n", i 3) ]; ("skip", i 1) ];
      shows "in the order of an index" {|FETCH 4 docs (IXSCAN n_1_m_-1 "[3, 3]" "[MinKey, MaxKey]" 4 keys)|} [ filter [ ("n", i 3) ]; ("sort", d [ ("m", i 1) ]) ];
      shows "in another order" "SORT 3 simple (COLLSCAN 40 docs)" [ ("sort", d [ ("s", i 1) ]); ("limit", i 3) ];
      shows "with some fields" {|PROJECTION_SIMPLE {s: 1} (FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys))|} [ filter [ ("n", i 3) ]; ("projection", d [ ("s", i 1) ]) ];
      shows "this or that" {|SUBPLAN (FETCH 6 docs (OR (IXSCAN n_1 "[3, 3]" 4 keys, IXSCAN t_1 "[5, 5]" 2 keys)))|}
        [ filter [ ("$or", l [ d [ ("n", i 3) ]; d [ ("t", i 5) ] ]) ] ];
      shows "or this, in one order" {|SUBPLAN (FETCH 8 docs (SORT_MERGE (IXSCAN n_1_m_-1 "[3, 3]" "[MaxKey, MinKey]" 4 keys, IXSCAN n_1_m_-1 "[5, 5]" "[inf, 3)" 4 keys)))|}
        [ filter [ ("$or", l [ d [ ("n", i 3) ]; d [ ("n", i 5); ("m", d [ ("$gt", i 3) ]) ] ]) ]; ("sort", d [ ("m", i (-1)) ]) ];
      shows "two values of one field" {|FETCH {s: {$eq: "x3"}} 8 docs (IXSCAN n_1 "[3, 3]" "[5, 5]" 8 keys)|}
        [ filter [ ("$or", l [ d [ ("n", i 3) ]; d [ ("n", i 5) ] ]); ("s", s "x3") ] ];
      shows "by an index that has all of them" {|FETCH {n: {$eq: 3}} 40 docs (IXSCAN t_1 "[MinKey, MaxKey]" 80 keys)|} [ filter [ ("n", i 3) ]; ("hint", s "t_1") ];
      shows "from one key to another" {|FETCH {n: {$gte: 5}} 4 docs (IXSCAN n_1_m_-1 4 keys)|}
        [ filter [ ("n", d [ ("$gte", i 5) ]) ]; ("hint", s "n_1_m_-1"); ("min", d [ ("n", i 5); ("m", i 25) ]); ("max", d [ ("n", i 6); ("m", i 26) ]) ];
      shows "without an index" {|COLLSCAN {n: {$eq: 3}} 40 docs|} [ filter [ ("n", i 3) ]; ("hint", d [ ("$natural", i 1) ]) ];
      shows "what nothing can match" "EOF predicateEvalsToFalse" [ filter [ ("n", d [ ("$in", l []) ]) ] ];
      check_eq "where there is nothing" ~show:Fun.id ~expected:"EOF nonExistentNamespace"
        ~got:(tree (get "queryPlanner.winningPlan" (explained run [ ("find", s "none") ])));
      let answer = explained run [ ("find", s "c"); filter [ ("n", d [ ("$gte", i 2); ("$ne", i 5) ]); ("s", d [ ("$exists", yes) ]) ] ] in
      is "the query as it is understood" "queryPlanner.parsedQuery"
        (d [ ("$and", l [ d [ ("n", d [ ("$gte", i 2) ]) ]; d [ ("s", d [ ("$exists", yes) ]) ]; d [ ("n", d [ ("$not", d [ ("$eq", i 5) ]) ]) ] ]) ]) answer;
      is "which collection" "queryPlanner.namespace" (s "t.c") answer;
      is "how many" "executionStats.nReturned" (i 28) answer;
      is "of how many" "executionStats.totalDocsExamined" (i 28) answer)

let%test_unit "other commands" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l indexes) ]);
      let shows = shows run and three = d [ ("n", i 3) ] in
      shows "all counted" "RECORD_STORE_FAST_COUNT 40 counted" [ ("count", s "c") ];
      shows "counted in an index" "COUNT 4 counted (COUNT_SCAN n_1 4 keys)" [ ("count", s "c"); ("query", three) ];
      shows "no further than asked" "COUNT 2 counted (COUNT_SCAN n_1 2 keys)" [ ("count", s "c"); ("query", three); ("limit", i 2) ];
      shows "different values" {|FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys)|} [ ("distinct", s "c"); ("key", s "s"); ("query", three) ];
      let change q more = l [ d (("q", q) :: ("u", d [ ("$set", d [ ("z", i 1) ]) ]) :: more) ] in
      shows "all of them updated" {|UPDATE 4 modified (FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys))|} [ ("update", s "c"); ("updates", change three [ ("multi", yes) ]) ];
      shows "one by its id" "EXPRESS_UPDATE _id_ 1 keys 1 docs 1 modified 0 deleted" [ ("update", s "c"); ("updates", change (d [ ("_id", i 3) ]) []) ];
      shows "all of them deleted" {|BATCHED_DELETE 4 deleted (FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys))|} [ ("delete", s "c"); ("deletes", l [ d [ ("q", three); ("limit", i 0) ] ]) ];
      shows "the first one taken" {|DELETE 1 deleted (LIMIT 1 (FETCH 1 docs (IXSCAN n_1_m_-1 "[3, 3]" "[MinKey, MaxKey]" 1 keys)))|}
        [ ("findAndModify", s "c"); ("query", three); ("sort", d [ ("m", i 1) ]); ("remove", yes) ];
      is "and nothing is gone" "n" (i 40) (run [ ("count", s "c") ]);
      is "nor changed" "n" (i 0) (run [ ("count", s "c"); ("query", d [ ("z", i 1) ]) ]);
      refused 20 (fun () -> run [ ("explain", d [ ("ping", i 1) ]) ]);
      refused 20 (fun () -> run [ ("explain", d [ ("explain", d [ ("find", s "c") ]) ]) ]);
      refused 59 (fun () -> run [ ("explain", d [ ("nope", i 1) ]) ]);
      refused 16 (fun () -> run [ ("explain", d [ ("delete", s "c"); ("deletes", l []) ]) ]);
      refused 2 (fun () -> run [ ("explain", d [ ("find", s "c"); ("hint", s "nope") ]) ]);
      refused 2 (fun () -> run [ ("explain", d [ ("find", s "c") ]); ("verbosity", s "loud") ]))

let%test_unit "pipelines, and views" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l indexes) ]);
      let three = d [ ("$match", d [ ("n", i 3) ]) ] and pipeline stages = [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d []) ] in
      shows run "one that is a find" {|LIMIT 2 (FETCH 2 docs (IXSCAN n_1_m_-1 "[3, 3]" "[MinKey, MaxKey]" 2 keys))|}
        (pipeline [ three; d [ ("$sort", d [ ("m", i 1) ]) ]; d [ ("$limit", i 2) ] ]);
      let answer = explained run (pipeline [ three; d [ ("$unwind", s "$t") ]; d [ ("$match", d [ ("t", i 4) ]) ]; d [ ("$out", s "o") ] ]) in
      is "what is read" "stages.0.nReturned" (i 4) answer;
      is "through an index" "stages.0.$cursor.executionStats.totalDocsExamined" (i 4) answer;
      is "what comes out of a stage" "stages.1.nReturned" (i 8) answer;
      is "and of the next" "stages.2.nReturned" (i 1) answer;
      is "where it would go" "stages.3.$out" (d [ ("coll", s "o"); ("db", s "t") ]) answer;
      is "which did not happen" "n" (i 0) (run [ ("count", s "o") ]);
      let shorter = run [ ("aggregate", s "c"); ("pipeline", l [ three ]); ("explain", yes) ] in
      is "said in the other way" "queryPlanner.winningPlan.inputStage.indexName" (s "n_1") shorter;
      is "where nothing is done" "executionStats" Null shorter;
      ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l [ d [ ("$match", d [ ("m", d [ ("$lt", i 20) ]) ]) ] ]) ]);
      let answer = explained run [ ("find", s "v"); ("filter", d [ ("n", i 3) ]) ] in
      is "a view uses what is below" "queryPlanner.winningPlan.inputStage.indexName" (s "n_1_m_-1") answer;
      is "and is that" "queryPlanner.namespace" (s "t.c") answer;
      is "both conditions in one search" "executionStats.totalKeysExamined" (i 2) answer)

let%test_unit "places" =
  with_client (fun _ run ->
      let point n = d [ ("type", s "Point"); ("coordinates", l [ i (n mod 10); i (n / 10) ]) ] in
      let docs = List.init 50 (fun n -> d [ ("_id", i n); ("g", point n); ("p", l [ i (n mod 10); i (n / 10) ]); ("a", i (n mod 3)) ]) in
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      ignore
        (run
           [ ("createIndexes", s "c");
             ("indexes", l [ index "g" [ ("g", s "2dsphere") ]; index "p" [ ("p", s "2d") ]; index "a_g" [ ("a", i 1); ("g", s "2dsphere") ] ]) ]);
      (* the numbers of cells are left out, and how much is read around a place *)
      let rec stages (stage : Bson.t) =
        let input = match Bson.get stage "inputStage" with Some input -> " < " ^ stages input | None -> "" in
        let bounds = match Bson.get stage "indexBounds" with Some bounds -> " " ^ Option.fold ~none:"" ~some:Bson.to_string (Bson.get bounds "a") | None -> "" in
        String.concat " " (List.filter_map (Bson.get_string stage) [ "stage"; "indexName" ]) ^ bounds ^ input
      in
      let shows what expected q ~n =
        let answer = explained run [ ("find", s "c"); ("filter", d q) ] in
        check_eq what ~show:Fun.id ~expected ~got:(stages (get "queryPlanner.winningPlan" answer));
        is what "executionStats.nReturned" (i n) answer;
        let read = Option.get (Bson.as_float (get "executionStats.totalDocsExamined" answer)) in
        check (what ^ ": no more than needed") (read >= float_of_int n && read < 40.)
      in
      let around = d [ ("$geometry", point 11); ("$maxDistance", i 200_000) ] in
      let square = l [ l [ l [ i 0; i 0 ]; l [ i 3; i 0 ]; l [ i 3; i 3 ]; l [ i 0; i 3 ]; l [ i 0; i 0 ] ] ] in
      shows "in an area" "FETCH < IXSCAN g " ~n:16 [ ("g", d [ ("$geoWithin", d [ ("$geometry", d [ ("type", s "Polygon"); ("coordinates", square) ]) ]) ]) ];
      shows "near one" "GEO_NEAR_2DSPHERE g < FETCH < IXSCAN g " ~n:9 [ ("g", d [ ("$near", around) ]) ];
      shows "near one, and something else" {|GEO_NEAR_2DSPHERE a_g < FETCH < IXSCAN a_g ["[1, 1]"]|} ~n:3 [ ("a", i 1); ("g", d [ ("$near", around) ]) ];
      shows "on the plane" "GEO_NEAR_2D p < FETCH < IXSCAN p " ~n:11 [ ("p", d [ ("$near", l [ i 1; i 1 ]); ("$maxDistance", i 2) ]) ];
      shows "in a box" "FETCH < IXSCAN p " ~n:9 [ ("p", d [ ("$geoWithin", d [ ("$box", l [ l [ i 0; i 0 ]; l [ i 2; i 2 ] ]) ]) ]) ];
      let within = explained run [ ("find", s "c"); ("filter", d [ ("p", d [ ("$geoWithin", d [ ("$box", l [ l [ i 0; i 0 ]; l [ i 2; i 2 ] ]) ]) ]) ]) ] in
      let bounds = Option.value ~default:[] (Bson.get_list (get "queryPlanner.winningPlan.inputStage.indexBounds" within) "p") in
      check "from cell to cell" (bounds <> [] && List.for_all (function Bson.String text -> Scanf.sscanf text "[%Ld, %Ld]" (fun a b -> a <= b) | _ -> false) bounds))

let%test_unit "a clustered collection" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]) ]);
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      let shows what expected q = shows run what expected [ ("find", s "c"); ("filter", d q) ] in
      shows "one" "EXPRESS_CLUSTERED_IXSCAN 0 keys 1 docs" [ ("_id", i 3) ];
      shows "some" "CLUSTERED_IXSCAN 4 docs" [ ("_id", d [ ("$gt", i 35) ]) ];
      shows "all" {|COLLSCAN {n: {$eq: 3}} 40 docs|} [ ("n", i 3) ])

let () = exit (run ())
