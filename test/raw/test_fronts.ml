(* Stages in front of a group, which let a document through or make another one of it, done where the documents lie: against those of OCaml on one
   document after the other. *)
open Support
open Test_calculate

let stages json = Option.get (Bson.get_list (Ejson.of_string ("{\"stages\":" ^ json ^ "}")) "stages")
let run pipeline docs = answer (fun () -> Query.Aggregate.run pipeline (List.to_seq docs))
let calculation pipeline = let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in Query.Calculation.of_grouping ~front by

(* what these stages make of the documents that are there, which has to be the same in both ways; and how many values C did not know, and how many
   documents came *)
let ask txn table json =
  let pipeline = Query.Aggregate.compile (stages json) in
  let t = Calculate.begin_ ~matches:(fun _ -> true) (Option.get (calculation pipeline)) in
  Fun.protect ~finally:(fun () -> Calculate.close t) (fun () ->
      let expected = run pipeline (List.map Raw.decode (all txn table ())) in
      let got = answer (fun () -> scanned txn table t; documents_of t) in
      (match (expected, got) with
       | Ok expected, Ok got -> same json ~expected:(Array expected) ~got:(Array got)
       | _ -> check (json ^ " fails, and with this number") (expected = got));
      (got, Calculate.odd t, Calculate.arrived t))

(* ---- whatever they are ------------------------------------------------------------------------------------------------------ *)

type counts = { mutable groups : int; mutable failed : int; mutable same_failure : int; mutable not_known : int; mutable known : int }

let same_groups counts txn table ?collation ?test ?matches pipeline ~asked docs =
  let from t = match Random.int 3 with 0 -> given (all txn table ()) t | 1 -> passing txn (List.map Codec.encode docs) t | _ -> scanned txn table ?test t in
  let what = String.concat ", " (List.map show asked) in
  let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in
  match Query.Calculation.of_grouping ?collation ?test ~front by with
  | None -> counts.not_known <- counts.not_known + 1
  | Some calculation -> (
    counts.known <- counts.known + 1;
    let counted = match matches with None -> docs | Some matches -> List.filter matches docs in
    let matches = Option.map (fun matches raw -> matches (Raw.decode raw)) matches in
    match (run pipeline counted, answer (fun () -> calculated ?collation ?matches from calculation)) with
    | Ok expected, Ok got -> counts.groups <- counts.groups + List.length got; same what ~expected:(Array expected) ~got:(Array got)
    | Error expected, Error got -> counts.failed <- counts.failed + 1; if expected = got then counts.same_failure <- counts.same_failure + 1
    | Ok _, Error code -> fail (Printf.sprintf "%s: C refuses it with %d" what code)
    | Error code, Ok _ -> fail (Printf.sprintf "%s: C does not refuse it with %d" what code))

let%test_unit "random stages in front of a random group" =
  Random.init 53;
  odd := 0;
  let counts = { groups = 0; failed = 0; same_failure = 0; not_known = 0; known = 0 } in
  with_table (fun txn table ->
      for round = 1 to 4000 do
        let vars = vars (Random_bson.pick (None :: None :: None :: None :: collations)) in
        let asked = Random_expressions.stages () in
        match Query.Aggregate.compile ~vars asked with
        | exception Query.Refused.Refused _ -> ()
        | pipeline ->
          let docs = Random_expressions.documents (if round mod 200 = 0 then 1500 else 1 + Random.int 40) in
          (* in most rounds only those that do not fail *)
          let docs = if Random.int 5 = 0 then docs else List.filter (fun doc -> Result.is_ok (run pipeline [ doc ])) docs in
          L.clear txn table;
          fill txn table docs;
          same_groups counts txn table ?collation:vars.collation pipeline ~asked docs
      done);
  check
    (Printf.sprintf "%d groups, %d values that C does not know, %d that fail, %d of them with the same number, %d of %d that C can do" counts.groups
       !odd counts.failed counts.same_failure counts.known (counts.known + counts.not_known))
    (counts.groups > 4000 && !odd > 10_000 && counts.failed > 100 && counts.same_failure > counts.failed * 9 / 10 && counts.known > counts.not_known)

(* ---- what C knows ------------------------------------------------------------------------------------------------------------------ *)

(* Of these it knows all, and asks OCaml for nothing. *)
let known =
  [ {|[{"$set": {"x": {"$multiply": ["$n", "$m"]}}}, {"$group": {"_id": "$s", "v": {"$sum": "$x"}, "first": {"$first": "$x"}, "m": {"$max": "$m"}}}]|};
    (* the name of something that is there, and of something that another stage has made *)
    {|[{"$set": {"n": {"$add": ["$n", 1]}}}, {"$set": {"n": {"$multiply": ["$n", "$n"]}, "m": "$n"}}, {"$group": {"_id": "$n", "m": {"$sum": "$m"}}}]|};
    (* in another document, whether that is there or not *)
    {|[{"$set": {"o.p": "$n", "z.a.b": "$m"}}, {"$group": {"_id": "$o.p", "b": {"$sum": "$z.a.b"}, "z": {"$last": "$z"}, "t": {"$max": "$o.t"}}}]|};
    {|[{"$set": {"s.x": "$n", "n": "$$REMOVE"}}, {"$group": {"_id": "$n", "x": {"$max": "$s.x"}, "s": {"$last": "$s"}}}]|};
    (* only what is named *)
    {|[{"$project": {"s": 1, "o.t": 1}},
       {"$group": {"_id": "$s", "t": {"$max": "$o.t"}, "p": {"$max": "$o.p"}, "o": {"$last": "$o"}, "n": {"$sum": "$n"}, "id": {"$max": "$_id"}}}]|};
    {|[{"$project": {"o": {"x": {"$add": ["$n", 1]}, "t": 1}, "_id": 0}},
       {"$group": {"_id": "$o.x", "t": {"$last": "$o.t"}, "o": {"$last": "$o"}, "all": {"$last": "$$ROOT"}}}]|};
    {|[{"$project": {"x": "$n", "y": "$o"}}, {"$project": {"z": "$y.t", "x": 1}}, {"$group": {"_id": "$z", "x": {"$sum": "$x"}, "y": {"$max": "$y"}}}]|};
    (* all but what is named *)
    {|[{"$unset": ["n", "o.t"]}, {"$group": {"_id": "$n", "t": {"$max": "$o.t"}, "p": {"$sum": "$o.p"}, "m": {"$sum": "$m"}}}]|};
    {|[{"$project": {"n": 0, "l": 0}}, {"$group": {"_id": {"n": "$n", "s": "$s"}, "l": {"$last": "$l"}, "o": {"$last": "$o"}}}]|};
    (* another document *)
    {|[{"$replaceRoot": {"newRoot": {"$ifNull": ["$o", {"p": 0}]}}}, {"$group": {"_id": "$t", "p": {"$sum": "$p"}}}]|};
    {|[{"$replaceWith": {"a": "$n", "b": {"c": "$m"}}},
       {"$group": {"_id": "$a", "c": {"$sum": "$b.c"}, "b": {"$last": "$b"}, "d": {"$last": "$b.d"}, "all": {"$last": "$$ROOT"}}}]|};
    {|[{"$replaceWith": {"a": "$n", "b": {"c": "$m"}}}, {"$set": {"b.d": "$a"}}, {"$group": {"_id": "$a", "c": {"$sum": "$b.c"}, "d": {"$last": "$b.d"}}}]|};
    (* what some do not pass *)
    {|[{"$match": {"$expr": {"$gt": ["$n", "$m"]}}}, {"$group": {"_id": "$s", "n": {"$sum": "$n"}}}]|};
    {|[{"$set": {"x": {"$add": ["$n", 1]}}}, {"$match": {"$expr": {"$gt": ["$x", 5]}}},
       {"$group": {"_id": "$s", "v": {"$sum": "$x"}, "first": {"$first": "$x"}}}]|};
    {|[{"$set": {"x": {"$add": ["$n", 1]}}}, {"$match": {"$expr": {"$and": [{"$gt": ["$x", 5]}, {"$or": [{"$lt": ["$x", "$m"]}, {"$ne": ["$s", "paid"]}]}]}}},
       {"$set": {"y": {"$multiply": ["$x", 2]}}}, {"$match": {"$expr": {"$lt": ["$y", 100]}}},
       {"$group": {"_id": null, "y": {"$sum": "$y"}, "n": {"$sum": 1}}}]|} ]

let%test_unit "what C knows" =
  let empty, documents, _ = Test_formulas.usual in
  with_table (fun txn table ->
      fill txn table (empty :: documents);
      List.iter (fun json -> let _, odd, _ = ask txn table json in if odd > 0 then fail (Printf.sprintf "C does not know %d values of %s" odd json)) known)

let%test_unit "with one that only OCaml knows all are done there" =
  let is_known json = Option.is_some (calculation (Query.Aggregate.compile (stages (Printf.sprintf {|[%s, {"$group": {"_id": "$x"}}]|} json)))) in
  check "this one is known" (is_known {|{"$set": {"x": {"$add": ["$a", 1]}}}|});
  List.iter (fun json -> check json (not (is_known json)))
    [ {|{"$set": {"x": {"$mergeObjects": ["$a", "$b"]}}}|}; {|{"$set": {"y": {"$dateToString": {"date": "$d"}}}}|};
      {|{"$set": {"x": {"$map": {"input": "$l", "in": "$$this.a"}}}}|};
      {|{"$replaceWith": {"$mergeObjects": ["$$ROOT", {"x": 1}]}}|}; {|{"$match": {"$expr": {"$regexMatch": {"input": "$a", "regex": "b"}}}}|} ]

(* ---- what cannot be computed --------------------------------------------------------------------------------------------------------- *)

(* A mongod computes all that stands in front of a group, whoever asks for it, for each document that comes so far. *)
let%test_unit "a mistake in front of a group" =
  let docs = List.init 3000 (fun n -> d [ ("g", Bson.Int (n mod 700)); ("a", Int n); ("b", Int (if n < 1400 then 1 else 0)); ("s", Bson.str "s") ]) in
  let y = {|{"$set": {"y": {"$divide": ["$a", "$b"]}}}|} in
  let only_those_with_b = {|{"$set": {"c": {"$add": ["$b", 1]}}}, {"$match": {"$expr": {"$eq": ["$c", 2]}}}|} in
  with_table (fun txn table ->
      fill txn table docs;
      let gives json = let got, _, _ = ask txn table json in Result.map List.length got in
      let group = {|{"$group": {"_id": "$g", "n": {"$sum": 1}}}|} in
      let fails code json = check json (gives json = Error code) and has n json = check json (gives json = Ok n) in
      fails 2 (Printf.sprintf "[%s, %s]" y group);
      List.iter (fun fold -> fails 2 (Printf.sprintf {|[%s, {"$group": {"_id": "$g", "y": {"$%s": "$y"}}}]|} y fold)) [ "first"; "last"; "sum"; "max" ];
      fails 2 (Printf.sprintf {|[%s, {"$group": {"_id": "$y"}}]|} y);
      (* also if a later stage leaves it out *)
      fails 2 (Printf.sprintf {|[%s, {"$project": {"g": 1}}, %s]|} y group);
      fails 2 (Printf.sprintf {|[{"$project": {"g": 1, "z": {"y": {"$divide": ["$a", "$b"]}}}}, {"$unset": "z"}, %s]|} group);
      (* but not one that has not come so far *)
      has 700 (Printf.sprintf "[%s, %s, %s]" only_those_with_b y group);
      fails 2 (Printf.sprintf "[%s, %s, %s]" y only_those_with_b group);
      (* of two in the same document it is that of the first stage *)
      let abs = {|{"$set": {"z": {"$abs": "$s"}}}|} in
      let late = {|{"$set": {"c": {"$add": ["$b", 1]}}}, {"$match": {"$expr": {"$eq": ["$c", 1]}}}|} in
      fails 2 (Printf.sprintf "[%s, %s, %s, %s]" late y abs group);
      fails 28765 (Printf.sprintf "[%s, %s, %s, %s]" late abs y group);
      (* another document has to be one *)
      fails 40228 (Printf.sprintf {|[{"$replaceRoot": {"newRoot": "$o"}}, %s]|} group);
      has 1 (Printf.sprintf {|[{"$replaceRoot": {"newRoot": {"x": "$o"}}}, %s]|} group))

let%test_unit "who is not let through is in no group" =
  let docs = List.init 5000 (fun n -> d [ ("a", Bson.Int n); ("squared", Decimal128 (string_of_int (n * n))) ]) in
  with_table (fun txn table ->
      fill txn table docs;
      let above what = Printf.sprintf {|[{"$set": {"x": %s}}, {"$match": {"$expr": {"$gt": ["$x", 4990]}}}, {"$group": {"_id": "$x"}}]|} what in
      (* C knows it, or for some of them only OCaml *)
      List.iter
        (fun (what, least, most) ->
          let got, odd, arrived = ask txn table (above what) in
          check "nine of them" (Result.map List.length got = Ok 9);
          check "all have come" (arrived = 5000);
          check (Printf.sprintf "C does not know %d values" odd) (odd >= least && odd <= most))
        [ ({|{"$add": ["$a", 0]}|}, 0, 0); ({|{"$cond": [{"$lt": ["$a", 3000]}, "$a", {"$sqrt": "$squared"}]}|}, 2000, 4000) ])
