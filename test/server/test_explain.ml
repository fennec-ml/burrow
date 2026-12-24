(* How a command is answered, as MongoDB tells it. What stands here was said by a mongod 8.3 of the same documents. *)

open Support

let docs = List.init 40 (fun n -> d [ ("_id", i n); ("n", i (n mod 10)); ("m", i n); ("s", s (Printf.sprintf "x%d" n)); ("t", l [ i n; i (n + 1) ]) ])
let index name keys = d [ ("key", d keys); ("name", s name) ]
let indexes = [ index "n_1" [ ("n", i 1) ]; index "n_1_m_-1" [ ("n", i 1); ("m", i (-1)) ]; index "t_1" [ ("t", i 1) ] ]

(* the stages from the outermost to the scan, with what matters of each: [LIMIT 2 (FETCH 2 docs (IXSCAN n_1 [3, 3] 2 keys))] *)
let rec tree (stage : Bson.t) =
  let says name = match Bson.get stage name with Some (String s) -> [ s ] | Some (Int n) -> [ string_of_int n ] | Some v -> [ Bson.to_string v ] | None -> [] in
  let bounds = match Bson.get stage "indexBounds" with Some (Document l) -> List.concat_map (fun (_, v) -> match v with Bson.Array l -> List.map (function Bson.String s -> "\"" ^ s ^ "\"" | v -> Bson.to_string v) l | _ -> []) l | _ -> [] in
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
      (* a mongod asks the documents for what is said of the [_id] *)
      let below n = ("_id", d [ ("$lt", i n) ]) in
      shows "an entry says of which document it is" {|FETCH 2 docs (IXSCAN n_1 "[3, 3]" {_id: {$lt: 20}} 2 keys)|} [ filter [ ("n", i 3); below 20 ] ];
      shows "but not what is in there" {|FETCH {s: {$eq: "x3"}} 2 docs (IXSCAN n_1 "[3, 3]" {_id: {$lt: 20}} 2 keys)|} [ filter [ ("n", i 3); ("s", s "x3"); below 20 ] ];
      shows "of each branch" {|SUBPLAN (FETCH 3 docs (OR (IXSCAN n_1 "[3, 3]" {_id: {$lt: 20}} 2 keys, IXSCAN t_1 "[5, 5]" {_id: {$not: {$eq: 4}}} 1 keys)))|}
        [ filter [ ("$or", l [ d [ ("n", i 3); below 20 ]; d [ ("t", i 5); ("_id", d [ ("$ne", i 4) ]) ] ]) ] ];
      (* one scan of an index for all of them, where a mongod has one for each if they are not of the same field alone *)
      let either l' = filter [ ("$or", l (List.map d l')) ] and n op v = ("n", d [ (op, i v) ]) in
      shows "two parts of an index" {|SUBPLAN (FETCH 20 docs (IXSCAN n_1 "[-inf, 3)" "(7, inf]" 20 keys))|} [ either [ [ n "$lt" 3 ]; [ n "$gt" 7 ] ] ];
      let next_page = either [ [ n "$lt" 5 ]; [ ("n", i 5); below 20 ] ] and said = "{$or: [{$and: [{_id: {$lt: 20}}, {n: {$eq: 5}}]}, {n: {$lt: 5}}]}" in
      shows "the next page of a list" ({|SUBPLAN (LIMIT 3 (FETCH 3 docs (IXSCAN n_1 "[5, 5]" "(5, -inf]" |} ^ said ^ " 3 keys)))")
        [ next_page; ("sort", d [ ("n", i (-1)); ("_id", i (-1)) ]); ("limit", i 3) ];
      shows "by an index that has all of them" {|FETCH {n: {$eq: 3}} 40 docs (IXSCAN t_1 "[MinKey, MaxKey]" 80 keys)|} [ filter [ ("n", i 3) ]; ("hint", s "t_1") ];
      shows "from one key to another" {|FETCH {n: {$gte: 5}} 4 docs (IXSCAN n_1_m_-1 4 keys)|}
        [ filter [ ("n", d [ ("$gte", i 5) ]) ]; ("hint", s "n_1_m_-1"); ("min", d [ ("n", i 5); ("m", i 25) ]); ("max", d [ ("n", i 6); ("m", i 26) ]) ];
      let many = filter [ ("n", d [ ("$gte", i 5) ]) ] and by_m = ("sort", d [ ("m", i (-1)) ]) and scan = {|(IXSCAN n_1_m_-1 "[5, inf]" "[MaxKey, MinKey]" 20 keys)|} in
      shows "entries are sorted, and only some documents fetched" ("FETCH 3 docs (SORT 3 default " ^ scan ^ ")") [ many; by_m; ("limit", i 3) ];
      shows "but for the first of them" ("FETCH 3 docs (SKIP 2 (SORT 5 default " ^ scan ^ "))") [ many; by_m; ("skip", i 2); ("limit", i 3) ];
      shows "and all others" ("FETCH 18 docs (SKIP 2 (SORT default " ^ scan ^ "))") [ many; by_m; ("skip", i 2); ("hint", s "n_1_m_-1") ];
      shows "with some fields of these" ("PROJECTION_SIMPLE {s: 1} (FETCH 3 docs (SORT 3 default " ^ scan ^ "))") [ many; by_m; ("limit", i 3); ("projection", d [ ("s", i 1) ]) ];
      (* MongoDB fetches all twenty before it sorts them *)
      shows "until there are enough" ("LIMIT 3 (FETCH {s: {$lt: \"x37\"}} 6 docs (SORT default " ^ scan ^ "))")
        [ filter [ ("n", d [ ("$gte", i 5) ]); ("s", d [ ("$lt", s "x37") ]) ]; by_m; ("limit", i 3) ];
      shows "without an index" {|COLLSCAN {n: {$eq: 3}} 40 docs|} [ filter [ ("n", i 3) ]; ("hint", d [ ("$natural", i 1) ]) ];
      shows "what nothing can match" "EOF predicateEvalsToFalse" [ filter [ ("n", d [ ("$in", l []) ]) ] ];
      check_eq "where there is nothing" ~show:Fun.id ~expected:"EOF nonExistentNamespace"
        ~got:(tree (get "queryPlanner.winningPlan" (explained run [ ("find", s "none") ])));
      let answer = explained run [ ("find", s "c"); filter [ ("n", d [ ("$gte", i 2); ("$ne", i 5) ]); ("s", d [ ("$exists", yes) ]) ] ] in
      is "the query as it is understood" "queryPlanner.parsedQuery"
        (d [ ("$and", l [ d [ ("n", d [ ("$gte", i 2) ]) ]; d [ ("s", d [ ("$exists", yes) ]) ]; d [ ("n", d [ ("$not", d [ ("$eq", i 5) ]) ]) ] ]) ]) answer;
      let op name v = d [ (name, v) ] in
      let on field name v = d [ (field, op name v) ] and all l' = op "$and" (l l') in
      let branches =
        [ d [ ("n", op "$gt" (i 3)); ("s", s "x") ]; on "m" "$not" (op "$lt" (i 5)); d [ ("m", op "$gt" (i 2)); ("n", i 1) ]; on "m" "$elemMatch" (op "$gt" (i 1));
          on "n" "$elemMatch" (d [ ("a", i 1) ]); on "m" "$not" (op "$eq" (i 5)); d [ ("n", i 1); ("m", op "$gte" (i 9)); ("s", s "y") ] ]
      in
      is "and in which order several of a kind are" "queryPlanner.parsedQuery"
        (op "$or"
           (l
              [ all [ on "n" "$eq" (i 1); on "s" "$eq" (s "y"); on "m" "$gte" (i 9) ]; all [ on "n" "$eq" (i 1); on "m" "$gt" (i 2) ];
                all [ on "s" "$eq" (s "x"); on "n" "$gt" (i 3) ]; on "n" "$elemMatch" (on "a" "$eq" (i 1)); on "m" "$elemMatch" (op "$gt" (i 1));
                on "m" "$not" (op "$eq" (i 5)); on "m" "$not" (op "$lt" (i 5)) ]))
        (explained run [ ("find", s "c"); filter [ ("$or", l branches) ] ]);
      is "which collection" "queryPlanner.namespace" (s "t.c") answer;
      is "how many" "executionStats.nReturned" (i 28) answer;
      is "of how many" "executionStats.totalDocsExamined" (i 28) answer;
      let by_variable = explained run [ ("find", s "c"); filter [ ("$expr", d [ ("$eq", l [ s "$n"; s "$$x" ]) ]) ]; ("let", d [ ("x", i 3) ]) ] in
      is "a variable of the command is a constant, by which an index finds it" "executionStats.totalKeysExamined" (i 4) by_variable)

let%test_unit "a find of many" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 10_000 (fun n -> d [ ("_id", i n); ("n", i (n mod 2)); ("m", i n) ]))) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ index "m_1" [ ("m", i 1) ] ]) ]);
      let from field n = ("filter", d [ (field, d [ ("$gte", i n) ]) ]) in
      let says what ~found ~read more =
        let answer = explained run (("find", s "c") :: more) in
        is what "executionStats.nReturned" (i found) answer;
        is (what ^ ", of how many") "executionStats.totalDocsExamined" (i read) answer
      in
      says "all" ~found:10_000 ~read:10_000 [];
      says "by an index" ~found:1500 ~read:1500 [ from "m" 8500 ];
      says "by their ids" ~found:1500 ~read:1500 [ from "_id" 8500 ];
      says "not all that are read" ~found:5000 ~read:10_000 [ ("filter", d [ ("n", i 1) ]) ];
      says "in another order" ~found:10_000 ~read:10_000 [ ("sort", d [ ("n", i 1) ]) ])

(* Each of them is a way of its own through the index, which are merged. Nobody else is answered while that is written down. *)
let%test_unit "a find of many values" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 3000 (fun n -> d [ ("_id", i n); ("n", i n); ("m", i (n * 7919 mod 3001)) ]))) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ index "n_1_m_1" [ ("n", i 1); ("m", i 1) ] ]) ]);
      let of_ n = [ ("find", s "c"); ("filter", d [ ("n", d [ ("$in", l (List.init n i)) ]) ]); ("sort", d [ ("m", i 1) ]); ("limit", i 5) ] in
      let stages n = get "executionStats.executionStages.inputStage.inputStage" (explained run (of_ n)) in
      let ways merge = match Bson.get_list merge "inputStages" with Some ways -> List.map (get "indexBounds.n") ways | None -> [] in
      let merge = stages 200 in
      is "merged" "stage" (s "SORT_MERGE") merge;
      check "each has its own" (ways merge = List.init 200 (fun n -> l [ s (Printf.sprintf "[%d, %d]" n n) ]));
      let began = Unix.gettimeofday () in
      let merge = stages 3000 in
      check "at once" (Unix.gettimeofday () -. began < 5.);
      is "merged as well" "stage" (s "SORT_MERGE") merge;
      check "all in one" (match ways merge with [ Array all ] -> List.length all = 3000 | _ -> false);
      is "and as many documents" "nReturned" (i 5) merge)

let%test_unit "other commands" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l indexes) ]);
      let shows = shows run and three = d [ ("n", i 3) ] in
      shows "all counted" "RECORD_STORE_FAST_COUNT 40 counted" [ ("count", s "c") ];
      shows "counted in an index" "COUNT 4 counted (COUNT_SCAN n_1 4 keys)" [ ("count", s "c"); ("query", three) ];
      shows "no further than asked" "COUNT 2 counted (COUNT_SCAN n_1 2 keys)" [ ("count", s "c"); ("query", three); ("limit", i 2) ];
      shows "without a look at a document" {|COUNT 2 counted (IXSCAN n_1 "[3, 3]" {_id: {$lt: 20}} 2 keys)|} [ ("count", s "c"); ("query", d [ ("n", i 3); ("_id", d [ ("$lt", i 20) ]) ]) ];
      let either l' = ("query", d [ ("$or", l (List.map (fun (op, v) -> d [ ("n", d [ (op, i v) ]) ]) l')) ]) in
      shows "in two parts of it" {|COUNT 20 counted (SUBPLAN (IXSCAN n_1 "[-inf, 3)" "(7, inf]" 20 keys))|}
        [ ("count", s "c"); either [ ("$lt", 3); ("$gt", 7) ] ];
      shows "different values" {|FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys)|} [ ("distinct", s "c"); ("key", s "s"); ("query", three) ];
      ignore (run [ ("insert", s "many"); ("documents", l (List.init 1000 (fun n -> d [ ("_id", i n); ("n", i (n mod 5)) ]))) ]);
      ignore (run [ ("createIndexes", s "many"); ("indexes", l [ index "n_1" [ ("n", i 1) ] ]) ]);
      shows "one entry for each value" {|DISTINCT_SCAN n_1 "[MinKey, MaxKey]" 5 keys 5 docs|} [ ("distinct", s "many"); ("key", s "n") ];
      shows "of some values" {|DISTINCT_SCAN n_1 "(2, inf]" 2 keys 2 docs|} [ ("distinct", s "many"); ("key", s "n"); ("query", d [ ("n", d [ ("$gt", i 2) ]) ]) ];
      let newest = d [ ("_id", s "$n"); ("last", d [ ("$first", s "$_id") ]) ] in
      let answer = explained run [ ("aggregate", s "many"); ("pipeline", l [ d [ ("$sort", d [ ("n", i 1) ]) ]; d [ ("$group", newest) ] ]); ("cursor", d []) ] in
      is "one document of each group" "stages.0.$cursor.queryPlanner.winningPlan.inputStage.stage" (s "DISTINCT_SCAN") answer;
      is "and no more of them" "stages.0.$cursor.executionStats.totalDocsExamined" (i 5) answer;
      let change q more = l [ d (("q", q) :: ("u", d [ ("$set", d [ ("z", i 1) ]) ]) :: more) ] in
      shows "all of them updated" {|UPDATE 4 modified (FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys))|} [ ("update", s "c"); ("updates", change three [ ("multi", yes) ]) ];
      shows "one by its id" "EXPRESS_UPDATE _id_ 1 keys 1 docs 1 modified 0 deleted" [ ("update", s "c"); ("updates", change (d [ ("_id", i 3) ]) []) ];
      shows "all of them deleted" {|BATCHED_DELETE 4 deleted (FETCH 4 docs (IXSCAN n_1 "[3, 3]" 4 keys))|} [ ("delete", s "c"); ("deletes", l [ d [ ("q", three); ("limit", i 0) ] ]) ];
      shows "the first one taken" {|DELETE 1 deleted (LIMIT 1 (FETCH 1 docs (IXSCAN n_1_m_-1 "[3, 3]" "[MinKey, MaxKey]" 1 keys)))|}
        [ ("findAndModify", s "c"); ("query", three); ("sort", d [ ("m", i 1) ]); ("remove", yes) ];
      shows "the first one changed" {|UPDATE 1 modified (FETCH 1 docs (SORT 1 default (IXSCAN n_1_m_-1 "[5, inf]" "[MaxKey, MinKey]" 20 keys)))|}
        [ ("findAndModify", s "c"); ("query", d [ ("n", d [ ("$gte", i 5) ]) ]); ("sort", d [ ("m", i (-1)) ]); ("update", d [ ("$set", d [ ("z", i 1) ]) ]) ];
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
      let bucket = d [ ("$bucket", d [ ("groupBy", s "$m"); ("boundaries", l [ i 0; i 10; i 25 ]); ("default", s "more") ]) ] in
      let answer = explained run (pipeline [ bucket ]) in
      let just v = d [ ("$const", v) ] in
      let within low high = d [ ("$and", l [ d [ ("$gte", l [ s "$m"; just (i low) ]) ]; d [ ("$lt", l [ s "$m"; just (i high) ]) ] ]) ] in
      let branch low high = d [ ("case", within low high); ("then", just (i low)) ] in
      let which = d [ ("branches", l [ branch 0 10; branch 10 25 ]); ("default", just (s "more")) ] in
      is "a bucket is a group" "stages.1.$group._id" (d [ ("$switch", which) ]) answer;
      is "that counts" "stages.1.$group.count" (d [ ("$sum", i 1) ]) answer;
      is "of so many" "stages.1.nReturned" (i 3) answer;
      is "in their order" "stages.2.$sort.sortKey" (d [ ("_id", i 1) ]) answer;
      (* a field with another name is looked for by the one that it has *)
      let first = "stages.0.$cursor." and by_n = d [ ("$group", d [ ("_id", s "$n"); ("m", d [ ("$sum", s "$m") ]) ]) ] in
      let answer = explained run (pipeline [ by_n; d [ ("$match", d [ ("_id", i 3); ("m", d [ ("$gt", i 5) ]) ]) ] ]) in
      is "one group is asked for" (first ^ "queryPlanner.parsedQuery") (d [ ("n", d [ ("$eq", i 3) ]) ]) answer;
      is "and no more is read" (first ^ "executionStats.totalDocsExamined") (i 4) answer;
      is "what is left to ask" "stages.2.$match" (d [ ("m", d [ ("$gt", i 5) ]) ]) answer;
      let renamed = d [ ("$project", d [ ("k", s "$n"); ("s", i 1) ]) ] in
      let answer = explained run (pipeline [ renamed; d [ ("$match", d [ ("k", i 3) ]) ]; d [ ("$unwind", s "$s") ] ]) in
      is "through the index of another name" (first ^ "executionStats.totalDocsExamined") (i 4) answer;
      let shorter = run [ ("aggregate", s "c"); ("pipeline", l [ three ]); ("explain", yes) ] in
      is "said in the other way" "queryPlanner.winningPlan.inputStage.indexName" (s "n_1") shorter;
      is "where nothing is done" "executionStats" Null shorter;
      ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l [ d [ ("$match", d [ ("m", d [ ("$lt", i 20) ]) ]) ] ]) ]);
      let answer = explained run [ ("find", s "v"); ("filter", d [ ("n", i 3) ]) ] in
      is "a view uses what is below" "queryPlanner.winningPlan.inputStage.indexName" (s "n_1_m_-1") answer;
      is "and is that" "queryPlanner.namespace" (s "t.c") answer;
      is "both conditions in one search" "executionStats.totalKeysExamined" (i 2) answer)

let%test_unit "columns" =
  with_client (fun _ run ->
      let doc n = d ([ ("_id", i n); ("n", i (n mod 10)); ("o", d [ ("p", i n) ]); ("x", s "x") ] @ if n mod 100 = 0 then [ ("t", s (String.make 2000 't')) ] else []) in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 2000 doc)) ]);
      let fields = ("wildcardProjection", d [ ("n", i 1); ("o.p", i 1); ("t", i 1) ]) in
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("$**", s "columnstore") ]); ("name", s "beside"); fields ] ]) ]);
      let pipeline stages = [ ("aggregate", s "c"); ("pipeline", l (List.map (fun (name, what) -> d [ (name, what) ]) stages)); ("cursor", d []) ] in
      let above = ("$match", d [ ("n", d [ ("$gte", i 5) ]) ]) and sum = ("$group", d [ ("_id", s "$n"); ("sum", d [ ("$sum", s "$o.p") ]) ]) in
      let shows = shows run in
      shows "counted" "COUNT 1000 counted (COLUMN_SCAN beside {n: {$gte: 5}} 2000 keys 0 docs)" [ ("count", s "c"); ("query", d [ ("n", d [ ("$gte", i 5) ]) ]) ];
      shows "what is too long to lie there is asked of its document" "COUNT 20 counted (COLUMN_SCAN beside {t: {$gt: \"\"}} 2000 keys 20 docs)"
        [ ("count", s "c"); ("query", d [ ("t", d [ ("$gt", s "") ]) ]) ];
      shows "different values" "COLUMN_SCAN beside {n: {$gte: 5}} 2000 keys 0 docs" [ ("distinct", s "c"); ("key", s "n"); ("query", d [ ("n", d [ ("$gte", i 5) ]) ]) ];
      shows "what it does not have" {|COUNT 2000 counted (COLLSCAN {x: {$eq: "x"}} 2000 docs)|} [ ("count", s "c"); ("query", d [ ("x", s "x") ]) ];
      let first_ones more = [ ("find", s "c"); ("filter", d [ ("n", d [ ("$gte", i 5) ]) ]); ("sort", d [ ("o.p", i (-1)) ]) ] @ more in
      shows "the first ones in an order" "FETCH 3 docs (SORT 3 default (COLUMN_SCAN beside {n: {$gte: 5}} 2000 keys 0 docs))" (first_ones [ ("limit", i 3) ]);
      shows "and those behind them" "FETCH 3 docs (SKIP 4 (SORT 7 default (COLUMN_SCAN beside {n: {$gte: 5}} 2000 keys 0 docs)))" (first_ones [ ("skip", i 4); ("limit", i 3) ]);
      let planned = run [ ("explain", d (pipeline [ above; ("$count", s "n") ])); ("verbosity", s "queryPlanner") ] in
      check "counted by a pipeline" (contains (Bson.to_string planned) "COLUMN_SCAN");
      let first = "stages.0.$cursor.executionStats." in
      let answer = explained run (pipeline [ above; sum; ("$sort", d [ ("sum", i (-1)) ]) ]) in
      check_eq "a group" ~show:Fun.id ~expected:"PROJECTION_SIMPLE {_id: 0, n: 1, o: 1} (COLUMN_SCAN beside {n: {$gte: 5}} 2000 keys 0 docs)"
        ~got:(tree (get (first ^ "executionStages") answer));
      is "so many count" "stages.0.nReturned" (i 1000) answer;
      is "in so many groups" "stages.1.nReturned" (i 5) answer;
      let half = ("$set", d [ ("h", d [ ("$divide", l [ s "$o.p"; i 2 ]) ]) ]) and small = ("$match", d [ ("h", d [ ("$lt", i 50) ]) ]) in
      let answer = explained run (pipeline [ above; half; small; sum ]) in
      List.iter
        (fun (what, stage, n) -> is what (Printf.sprintf "stages.%d.nReturned" stage) (i n) answer)
        [ ("the first condition", 0, 1000); ("a stage that computes", 1, 1000); ("the condition on it", 2, 50); ("the group", 3, 5) ];
      is "all of it from the columns" (first ^ "totalDocsExamined") (i 0) answer;
      is "which are kept" "stages.0.$cursor.queryPlanner.winningPlan.inputStage.keyPattern" (d [ ("$**", s "columnstore") ]) answer;
      (* the parts of a $facet: what several have read together is shown, or how the first one has come to its own *)
      let part name stages = (name, l (List.map (fun (name, what) -> d [ (name, what) ]) stages)) in
      let many = part "many" [ ("$count", s "n") ] and each = part "each" [ sum ] and page = part "page" [ ("$sort", d [ ("x", i 1); ("_id", i 1) ]); ("$limit", i 3) ] in
      let of_facets what front parts ~plan ~came =
        let answer = explained run (pipeline ((above :: front) @ [ ("$facet", d parts); ("$unset", s "page") ])) in
        check_eq what ~show:Fun.id ~expected:plan ~got:(tree (get (first ^ "executionStages") answer));
        List.iteri (fun stage n -> is (Printf.sprintf "%s, stage %d" what stage) (Printf.sprintf "stages.%d.nReturned" stage) (i n) answer) (came @ [ 1; 1 ])
      in
      let by_columns fields = "PROJECTION_SIMPLE {_id: 0, " ^ fields ^ "n: 1, o: 1} (COLUMN_SCAN beside {n: {$gte: 5}} 4000 keys 0 docs)" in
      let planned = run [ ("explain", d (pipeline [ above; ("$facet", d [ each; many ]) ])); ("verbosity", s "queryPlanner") ] in
      let first = "stages.0.$cursor.queryPlanner.winningPlan.inputStage." in
      is "the first of them, before it is done" (first ^ "stage") (s "COLUMN_SCAN") planned;
      is "and for which documents" (first ^ "filter") (d [ ("n", d [ ("$gte", i 5) ]) ]) planned;
      of_facets "each by the columns" [] [ each; many ] ~plan:(by_columns "") ~came:[ 1000 ];
      of_facets "one of them reads documents" [] [ each; many; page ] ~plan:"COLLSCAN {n: {$gte: 5}} 2000 docs" ~came:[ 1000 ];
      of_facets "with a condition on what is computed for all" [ half; small ] [ each; many ] ~plan:(by_columns "h: 1, ") ~came:[ 1000; 1000; 50 ])

let%test_unit "places" =
  with_client (fun _ run ->
      let pair n = l [ Bson.float (float n /. 100.); Bson.float (float n /. 200.) ] in
      let point n = d [ ("type", s "Point"); ("coordinates", pair n) ] in
      let place n = d [ ("_id", i n); ("c", i (n mod 5)); ("r", i (n mod 7)); ("p", point n); ("flat", pair n) ] in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 200 place)) ]);
      let sphere = s "2dsphere" and plane = s "2d" in
      let indexes = [ index "p" [ ("p", sphere) ]; index "c_p" [ ("c", i 1); ("p", sphere) ]; index "flat" [ ("flat", plane) ] ] in
      ignore (run [ ("createIndexes", s "c"); ("indexes", l indexes) ]);
      let near ?(from = []) n = ("p", d [ ("$near", d (("$geometry", point n) :: from)) ]) and circle = ("p", d [ ("$geoWithin", d [ ("$centerSphere", l [ pair 50; Bson.float 0.001 ]) ]) ]) in
      let find ?(skip = 0) ?(limit = 0) q = [ ("find", s "c"); ("filter", d q); ("skip", i skip); ("limit", i limit) ] in
      (* the cells and what is read of them are not those of MongoDB *)
      let rec stages stage =
        let inputs = match (Bson.get stage "inputStage", Bson.get_list stage "inputStages") with Some one, _ -> [ one ] | None, Some l -> l | None, None -> [] in
        let says name = match Bson.get stage name with Some v -> [ (match v with String s -> s | v -> Bson.to_string v) ] | None -> [] in
        String.concat " " (says "stage" @ says "indexName" @ says "filter") ^ if inputs = [] then "" else Printf.sprintf " (%s)" (String.concat ", " (List.map stages inputs))
      in
      let number answer path = match get path answer with Int n -> n | v -> failwith (path ^ ": " ^ Bson.to_string v) in
      let shows what expected ~keys command =
        let answer = explained run command in
        check_eq what ~show:Fun.id ~expected ~got:(stages (get "executionStats.executionStages" answer));
        List.iter
          (fun counted -> if number answer ("executionStats." ^ counted) > keys then failwith (Printf.sprintf "%s: %d of %s" what (number answer ("executionStats." ^ counted)) counted))
          [ "totalKeysExamined"; "totalDocsExamined" ];
        answer
      in
      let answer = shows "the nearest" "LIMIT (GEO_NEAR_2DSPHERE p (FETCH (IXSCAN p)))" ~keys:40 (find [ near 20 ] ~limit:3) in
      is "of all there are" "executionStats.nReturned" (i 3) answer;
      ignore (shows "of one category" "LIMIT (SKIP (GEO_NEAR_2DSPHERE c_p (FETCH (IXSCAN c_p))))" ~keys:40 (find [ ("c", i 2); near 20 ] ~skip:1 ~limit:3));
      ignore
        (shows "and what no index knows" "LIMIT (FETCH {r: {$eq: 2}} (GEO_NEAR_2DSPHERE p (FETCH (IXSCAN p))))" ~keys:60
           (find [ ("r", i 2); near 20 ~from:[ ("$minDistance", i 1000); ("$maxDistance", i 500_000) ] ] ~limit:3));
      ignore (shows "on a plane" "LIMIT (GEO_NEAR_2D flat (FETCH (IXSCAN flat)))" ~keys:40 (find [ ("flat", d [ ("$near", pair 20) ]) ] ~limit:3));
      let answer = shows "in a circle" {|FETCH {p: {$geoWithin: {$centerSphere: [[0.5, 0.25], 0.001]}}} (IXSCAN p)|} ~keys:20 (find [ circle ]) in
      is "as many as there are" "executionStats.nReturned" (i 11) answer;
      let answer = shows "of one category there" {|FETCH {p: {$geoWithin: {$centerSphere: [[0.5, 0.25], 0.001]}}} (IXSCAN c_p)|} ~keys:6 (find [ ("c", i 0); circle ]) in
      is "from where to where" "executionStats.executionStages.inputStage.indexBounds.c" (l [ s "[0, 0]" ]) answer;
      let is_cells = function Bson.String text -> Scanf.sscanf text "[%Ld, %Ld]" (fun a b -> a <= b) | _ -> false in
      check "from cell to cell" (match get "executionStats.executionStages.inputStage.indexBounds.p" answer with Array (_ :: _ as cells) -> List.for_all is_cells cells | _ -> false);
      let counted = explained run [ ("count", s "c"); ("query", d [ circle ]) ] in
      is "how many" "executionStats.executionStages.nCounted" (i 11) counted;
      is "through the index" "executionStats.executionStages.inputStage.inputStage.indexName" (s "p") counted;
      let stage name v = d [ (name, v) ] in
      let search = stage "$geoNear" (d [ ("near", point 20); ("key", s "p"); ("distanceField", s "far"); ("query", d [ ("c", i 1) ]) ]) in
      let answer = explained run [ ("aggregate", s "c"); ("pipeline", l [ search; stage "$limit" (i 3); stage "$project" (d [ ("far", i 1) ]) ]); ("cursor", d []) ] in
      is "a stage" "stages.0.$geoNearCursor.executionStats.executionStages.inputStage.indexName" (s "c_p") answer;
      is "and what comes from it" "stages.0.nReturned" (i 3) answer;
      is "to the next" "stages.1.nReturned" (i 3) answer)

let%test_unit "a clustered collection" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]) ]);
      ignore (run [ ("insert", s "c"); ("documents", l docs) ]);
      let shows what expected q = shows run what expected [ ("find", s "c"); ("filter", d q) ] in
      shows "one" "EXPRESS_CLUSTERED_IXSCAN 0 keys 1 docs" [ ("_id", i 3) ];
      shows "some" "CLUSTERED_IXSCAN 4 docs" [ ("_id", d [ ("$gt", i 35) ]) ];
      shows "all" {|COLLSCAN {n: {$eq: 3}} 40 docs|} [ ("n", i 3) ])
