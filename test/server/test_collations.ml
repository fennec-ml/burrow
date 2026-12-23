(* How texts are compared, as a client says it. What stands here was said by a mongod 8.3. *)
open Support

let in_full strength =
  d
    [ ("locale", s "en"); ("caseLevel", no); ("caseFirst", s "off"); ("strength", i strength); ("numericOrdering", no); ("alternate", s "non-ignorable");
      ("maxVariable", s "punct"); ("normalization", no); ("backwards", no); ("version", s "57.1") ]

let any_case = d [ ("locale", s "en"); ("strength", i 2) ]
let by = ("collation", any_case)
let named text = d [ ("name", s text) ]
let up = i 1
let set n = d [ ("$set", d [ ("n", i n) ]) ]

let people = [ d [ ("_id", i 1); ("name", s "ada") ]; d [ ("_id", i 2); ("name", s "Ada") ]; d [ ("_id", i 3); ("name", s "bob") ]; d [ ("_id", i 4); ("name", i 5) ] ]
let insert ?(into = "c") docs = [ ("insert", s into); ("documents", l docs) ]
let index ?(of_ = "c") ?(keys = [ ("name", up) ]) name options = [ ("createIndexes", s of_); ("indexes", l [ d ([ ("key", d keys); ("name", s name) ] @ options) ]) ]
let with_people f = with_client (fun server run -> ignore (run (insert people)); f server run)

let refused_with what code text f =
  let is_so = function Query.Refused.Refused (c, why) -> c = code && String.ends_with ~suffix:text why | _ -> false in
  check_raises what is_so f

let%test_unit "every statement can say one" =
  with_people (fun server run ->
      let ada = named "ADA" in
      let find more = ids (run ([ ("find", s "c"); ("filter", ada) ] @ more)) in
      let says what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected ~got in
      says "found" (l [ i 1; i 2 ]) (find [ by ]);
      List.iter (fun none -> says "not found" (l []) (find [ ("collation", d none) ])) [ []; [ ("locale", s "simple") ] ];
      is "counted" "n" (i 2) (run [ ("count", s "c"); ("query", ada); by ]);
      is "each once" "values" (l [ i 5; s "ada"; s "bob" ]) (run [ ("distinct", s "c"); ("key", s "name"); by ]);
      let groups = [ d [ ("$group", d [ ("_id", s "$name"); ("n", d [ ("$sum", up) ]) ]) ]; d [ ("$sort", d [ ("_id", up) ]) ] ] in
      is "in groups" "cursor.firstBatch.1" (d [ ("_id", s "ada"); ("n", i 2) ]) (run [ ("aggregate", s "c"); ("pipeline", l groups); ("cursor", d []); by ]);
      let statement ?(more = []) n = d ([ ("q", ada); ("u", set n) ] @ more) in
      let answer =
        run
          [ ("update", s "c"); ("ordered", no);
            ("updates", l [ statement 1 ~more:[ ("multi", yes); by ]; statement 2; statement 3 ~more:[ ("collation", d [ ("locale", s "xx") ]) ]; statement 4 ~more:[ by ] ]) ]
      in
      is "changed by those that say it" "n" (i 3) answer;
      is "which one is wrong" "writeErrors.0.index" (i 2) answer;
      is "and why" "writeErrors.0.errmsg" (s {|Field 'locale' is invalid in: {locale: "xx"}|}) answer;
      let one more = d ([ ("update", i 0); ("filter", ada); ("updateMods", set 5) ] @ more) in
      let ops = l [ one [ ("multi", yes); by ]; one []; d [ ("delete", i 0); ("filter", named "BOB"); by ] ] in
      let answer = Client.run (server.connect ()) ~db:"admin" [ ("bulkWrite", i 1); ("ops", ops); ("nsInfo", l [ d [ ("ns", s "t.c") ] ]) ] in
      is "changed in bulk" "nMatched" (i 2) answer;
      is "removed in bulk" "nDeleted" (i 1) answer;
      is "taken" "value._id" (i 2) (run [ ("findAndModify", s "c"); ("query", ada); ("sort", d [ ("_id", i (-1)) ]); ("remove", yes); by ]);
      is "removed" "n" (i 1) (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", ada); ("limit", i 0) ]; d [ ("q", ada); ("limit", i 0); by ] ]) ]))

let%test_unit "what is none" =
  with_people (fun _ run ->
      let find given () = run [ ("find", s "c"); ("collation", given) ] in
      List.iter
        (fun (code, given) -> refused code (find given))
        [ (14, Null); (14, s "en"); (40414, d [ ("strength", i 2) ]); (40415, d [ ("locale", s "en"); ("nope", i 1) ]); (14, d [ ("locale", i 1) ]);
          (2, d [ ("locale", s "") ]); (2, d [ ("locale", s "en"); ("strength", i 6) ]); (2, d [ ("locale", s "en"); ("strength", i 1); ("backwards", yes) ]);
          (2, d [ ("locale", s "en"); ("strength", i 2); ("caseFirst", s "upper") ]); (161, d [ ("locale", s "en"); ("version", s "58") ]);
          (72, d [ ("locale", s "zh@collation=zhuyin") ]) ];
      refused_with "a hint" 2 {|Field 'locale' is invalid in: {locale: "de_XX@x"}. Did you mean 'de'?|} (find (d [ ("locale", s "de_XX@x") ])))

let%test_unit "an index has one" =
  with_people (fun _ run ->
      let after name options = run (index name options) in
      is "with it" "numIndexesAfter" (i 2) (after "any_case" [ by ]);
      is "the same in other words" "note" (s "all indexes already exist") (after "any_case" [ ("collation", d [ ("strength", i 2); ("locale", s "en") ]) ]);
      refused_with "by another name" 85 "Index already exists with a different name: any_case" (fun () -> after "other" [ by ]);
      refused 86 (fun () -> after "any_case" [ ("collation", d [ ("locale", s "en") ]) ]);
      is "with another, and none" "numIndexesAfter" (i 4) (ignore (after "case" [ ("collation", d [ ("locale", s "en") ]) ]); after "bytes" [ ("collation", d [ ("locale", s "simple") ]) ]);
      let partial = [ ("partialFilterExpression", named "X"); by; ("hidden", yes) ] in
      ignore (run (index "partial" ~keys:[ ("n", up) ] partial));
      let of_index name keys more = d ([ ("v", i 2); ("key", d [ (keys, up) ]); ("name", s name) ] @ more) in
      check_eq "listed" ~show:Bson.to_string
        ~expected:
          (l
             [ of_index "_id_" "_id" []; of_index "any_case" "name" [ ("collation", in_full 2) ]; of_index "case" "name" [ ("collation", in_full 3) ]; of_index "bytes" "name" [];
               of_index "partial" "n" [ ("hidden", yes); ("partialFilterExpression", named "X"); ("collation", in_full 2) ] ])
        ~got:(l (batch (run [ ("listIndexes", s "c") ])));
      refused 181 (fun () -> run [ ("dropIndexes", s "c"); ("index", d [ ("name", up) ]) ]);
      List.iter (fun kind -> refused 67 (fun () -> run (index "none" ~keys:[ ("p", s kind) ] [ by ]))) [ "2d"; "text" ];
      is "of places and hashes" "numIndexesAfter" (i 7) (List.fold_left (fun _ kind -> run (index kind ~keys:[ ("p", s kind) ] [ by ])) Null [ "2dsphere"; "hashed" ]))

let%test_unit "two that are the same to a unique one" =
  with_client (fun _ run ->
      ignore (run (insert [ d [ ("_id", i 1); ("name", s "ada"); ("n", i 5) ] ]));
      ignore (run (index "both" ~keys:[ ("name", up); ("n", up) ] [ ("unique", yes); by ]));
      let answer = run (insert [ d [ ("_id", i 2); ("name", s "ADA"); ("n", i 5) ] ]) in
      let told what expected = is what ("writeErrors.0." ^ what) expected answer in
      told "code" (i 11000);
      told "errmsg"
        (s
           (Printf.sprintf {|E11000 duplicate key error collection: t.c index: both collation: %s dup key: { name: "CollationKey(0x292f290107)", n: 5 }|}
              (Shown.value (in_full 2))));
      told "keyPattern" (d [ ("name", up); ("n", up) ]);
      told "keyValue" (d [ ("name", s "292f290107"); ("n", i 5) ]);
      told "hexEncoded" (l [ yes; no ]);
      told "collation" (in_full 2);
      is "others are not" "n" (i 1) (run (insert [ d [ ("_id", i 2); ("name", s "\u{e4}da"); ("n", i 5) ] ]));
      let symbol = d [ ("name", Symbol "x") ] in
      is "one that is a symbol" "writeErrors.0.code" (i 201) (run (insert [ symbol ])))

let%test_unit "which index a query has" =
  with_people (fun _ run ->
      ignore (run (index "any_case" [ by ]));
      let explained ?(by = [ by ]) more = run [ ("explain", d ([ ("find", s "c") ] @ more @ by)); ("verbosity", s "queryPlanner") ] in
      let plan name = "queryPlanner.winningPlan." ^ name in
      let from text = ("filter", d [ ("name", d [ ("$gte", text) ]) ]) and in_order = ("sort", d [ ("name", up) ]) in
      let answer = explained [ from (s "ADA"); in_order ] in
      is "asked" "queryPlanner.collation" (in_full 2) answer;
      is "one that is sorted" (plan "stage") (s "FETCH") answer;
      is "between which keys" (plan "inputStage.indexBounds.name") (l [ s "[CollationKey(0x292f290107), {})" ]) answer;
      is "whose" (plan "inputStage.collation") (in_full 2) answer;
      let other = [ ("collation", d [ ("locale", s "en"); ("strength", i 1) ]) ] in
      List.iter (fun by -> is "none for texts under another" (plan "stage") (s "COLLSCAN") (explained ~by [ from (s "ADA") ])) [ other; [] ];
      List.iter (fun by -> is "but for numbers" (plan "inputStage.indexBounds.name") (l [ s "[5, inf]" ]) (explained ~by [ from (i 5) ])) [ other; [] ];
      let one_of names = d [ ("name", d [ ("$in", l (List.map s names)) ]) ] in
      is "two that are the same are one" "queryPlanner.parsedQuery" (one_of [ "ADA"; "bob" ]) (explained [ ("filter", one_of [ "ADA"; "bob"; "ada" ]) ]);
      let hinted ?by () = explained ?by [ ("hint", s "any_case"); ("min", named "a"); ("max", named "b") ] in
      is "from key to key" (plan "stage") (s "FETCH") (hinted ());
      refused 51174 (hinted ~by:other))

let%test_unit "a collection has one" =
  with_client (fun _ run ->
      let create ?(more = []) by = run ([ ("create", s "c"); ("collation", by) ] @ more) in
      let id_index by = [ ("idIndex", d [ ("key", d [ ("_id", up) ]); ("name", s "_id_"); ("collation", by) ]) ] in
      List.iter (fun other -> refused 2 (fun () -> create any_case ~more:(id_index other))) [ d []; d [ ("locale", s "simple") ]; d [ ("locale", s "en") ] ];
      refused 40414 (fun () -> create (d []));
      ignore (create any_case ~more:(id_index any_case));
      ignore (create any_case);
      refused 48 (fun () -> create (d [ ("locale", s "en") ]));
      refused 40415 (fun () -> run [ ("collMod", s "c"); by ]);
      let listed = run [ ("listCollections", i 1) ] in
      is "listed" "cursor.firstBatch.0.options" (d [ ("collation", in_full 2) ]) listed;
      is "that of its _id" "cursor.firstBatch.0.idIndex.collation" (in_full 2) listed;
      ignore (run (insert (d [ ("_id", s "x"); ("name", s "X") ] :: people)));
      is "its _id" "writeErrors.0.keyValue._id" (s "570105") (run (insert [ d [ ("_id", s "X") ] ]));
      let find more = ids (run ([ ("find", s "c"); ("filter", named "ADA") ] @ more)) in
      check "asked without a word" (find [] = l [ i 1; i 2 ] && find [ ("collation", d [ ("locale", s "simple") ]) ] = l []);
      ignore (run (index "its" []));
      ignore (run (index "bytes" [ ("collation", d [ ("locale", s "simple") ]) ]));
      let indexes = run [ ("listIndexes", s "c") ] in
      is "an index has it too" "cursor.firstBatch.1.collation" (in_full 2) indexes;
      is "unless it says otherwise" "cursor.firstBatch.2.collation" Null indexes;
      refused 67 (fun () -> run (index "words" ~keys:[ ("t", s "text") ] []));
      refused 96 (fun () -> run [ ("dataSize", s "t.c"); ("min", d [ ("_id", i 1) ]); ("max", d [ ("_id", i 3) ]) ]))

let%test_unit "a copy has it, and what else is said of it" =
  with_client (fun server run ->
      let validator = ("validator", d [ ("name", d [ ("$ne", s "X") ]) ]) and images = ("changeStreamPreAndPostImages", d [ ("enabled", yes) ]) in
      ignore (run [ ("create", s "c"); by; validator; images ]);
      ignore (run (insert people));
      let options ?(db = "t") name =
        let listed = Client.run (server.connect ()) ~db [ ("listCollections", i 1); ("filter", d [ ("name", s name) ]) ] in
        List.map fst (Bson.fields (get "cursor.firstBatch.0.options" listed)) in
      let copied what expected got = check_eq what ~show:(String.concat ", ") ~expected ~got in
      let kept = [ "changeStreamPreAndPostImages"; "validator"; "collation" ] in
      copied "as it is made" kept (options "c");
      ignore (run [ ("cloneCollectionAsCapped", s "c"); ("toCollection", s "copy"); ("size", i 10_000) ]);
      copied "a copy" ([ "capped"; "size" ] @ kept) (options "copy");
      is "which refuses what it refused" "writeErrors.0.code" (i 121) (run (insert ~into:"copy" [ named "x" ]));
      ignore (Client.run (server.connect ()) ~db:"admin" [ ("renameCollection", s "t.c"); ("to", s "u.c") ]);
      copied "in another database" kept (options ~db:"u" "c"))

let%test_unit "a view has its own, and no other" =
  with_people (fun server run ->
      ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []); by ]);
      let find more = run ([ ("find", s "v"); ("filter", named "ADA") ] @ more) in
      check "by it" (ids (find []) = l [ i 1; i 2 ] && ids (find [ by ]) = l [ i 1; i 2 ]);
      let other = ("collation", d [ ("locale", s "en") ]) in
      List.iter
        (fun cmd -> refused_with "another" 167 "Cannot override a view's default collation" (fun () -> run (cmd @ [ other ])))
        [ [ ("find", s "v") ]; [ ("count", s "v") ]; [ ("distinct", s "v"); ("key", s "name") ]; [ ("aggregate", s "v"); ("pipeline", l []); ("cursor", d []) ] ];
      let union = [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$unionWith", s "v") ] ]); ("cursor", d []) ] in
      refused 167 (fun () -> run union);
      check "read by who has the same" (List.length (batch (run (union @ [ by ]))) = 8);
      let update = d [ ("update", i 0); ("filter", d []); ("updateMods", set 1); other ] in
      let answer = Client.run (server.connect ()) ~db:"admin" [ ("bulkWrite", i 1); ("ops", l [ update ]); ("nsInfo", l [ d [ ("ns", s "t.v") ] ]) ] in
      is "it is not written to, whatever is said" "cursor.firstBatch.0.code" (i 166) answer)

let%test_unit "what a validator says of a document" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); by; ("validator", d [ ("name", s "ada"); ("n", d [ ("$in", l [ s "x"; i 1 ]) ]) ]) ]);
      let insert n = run (insert [ d [ ("name", s "ADA"); ("n", n) ] ]) in
      is "goes in" "n" (i 1) (insert (s "X"));
      let answer = insert (i 5) and clause n what = Printf.sprintf "writeErrors.0.errInfo.details.clausesNotSatisfied.%d%s" n what in
      is "what is wrong with one" (clause 0 ".details.consideredValue") (i 5) answer;
      is "and nothing else" (clause 1 "") Null answer)

let () = exit (run ())
