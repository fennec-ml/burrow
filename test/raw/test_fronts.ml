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
       {"$group": {"_id": null, "y": {"$sum": "$y"}, "n": {"$sum": 1}}}]|};
    {|[{"$match": {"$nor": [{"$expr": {"$gt": ["$n", "$m"]}}, {"$expr": {"$eq": ["$k", "$n"]}}]}}, {"$group": {"_id": "$s", "n": {"$sum": "$n"}}}]|};
    {|[{"$match": {"$or": [{"$expr": {"$gt": ["$n", "$m"]}}, {"$and": [{"$expr": {"$gt": ["$m", 3]}}, {"$expr": "$f"}]}]}},
       {"$group": {"_id": "$s", "n": {"$sum": "$n"}}}]|} ]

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
      (* or if it is in another document, which nobody asks for it *)
      fails 2 (Printf.sprintf {|[{"$replaceWith": {"g": "$g", "z": {"y": {"$divide": ["$a", "$b"]}}}}, %s]|} group);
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

(* ---- with little room ---------------------------------------------------------------------------------------------------- *)

(* What the formula has for each document, gate after gate and then what stands behind them, while it has to stop all the time: what OCaml has, or
   that C does not know. Whoever does not get through a gate needs nothing more, nor does a mistake. *)
let same_results (counts : Test_formulas.counts) txn table ~what (formula : Query.Formula.t) fields (column : int -> Query.Calculation.column) docs =
  L.clear txn table;
  fill txn table docs;
  let deciding = Random.int (Array.length fields + 1) and flags = List.map (Fun.const 1) docs in
  let source = Test_formulas.recode fields deciding (all txn table ()) flags (Random.bool ()) (Random.bits ()) in
  let got, pauses, parts = Test_formulas.compute source formula fields None false in
  ignore (Test_formulas.close source);
  counts.pauses <- counts.pauses + pauses;
  counts.parts <- counts.parts + parts;
  let columns = List.init (Array.length formula.results) column in
  let is_odd = Test_formulas.is_odd and is_true = Test_formulas.bytes_of (Bool true) in
  let run doc (column : Query.Calculation.column) =
    match column.value doc with v -> Some (Test_formulas.bytes_of v) | exception Query.Refused.Refused _ -> None
  in
  (* it asks OCaml for something before a gate is closed *)
  let rec asks n = function [] -> false | v :: others -> is_odd v || ((n >= formula.gates || v = is_true) && asks (n + 1) others) in
  let rec are_same doc n expected got =
    match (expected, got) with
    | v :: expected, mine :: got ->
      if is_odd mine then counts.odd <- counts.odd + 1
      else if Some mine = v then counts.values <- counts.values + 1
      else begin
        let v = Option.fold ~none:"a mistake" ~some:Test_formulas.shown v in
        fail (Printf.sprintf "%s: %d of %s is %s, and C has %s" what n (show doc) v (Test_formulas.shown mine))
      end;
      if n >= formula.gates || v = Some is_true then are_same doc (n + 1) expected got
    | _ -> ()
  in
  let one doc got =
    let expected = List.map (run doc) columns in
    (* a mistake in front of the group is one of all that is asked for *)
    if List.exists Option.is_some expected then are_same doc 0 expected got
    else if asks 0 got then counts.failed <- counts.failed + 1
    else fail (Printf.sprintf "%s: C does not see the mistake in %s" what (show doc))
  in
  let n = List.length columns in
  let got = Array.of_list (List.rev got) in
  check "as many values" (Array.length got = n * List.length docs);
  List.iteri (fun k doc -> one doc (Array.to_list (Array.sub got (k * n) n))) docs

let computed pipeline =
  match calculation pipeline with Some { computed = Some (formula, column); fields; _ } -> Some (formula, fields, column) | _ -> None

let%test_unit "random stages, while there is little room" =
  Random.init 67;
  let counts = Test_formulas.counted () in
  with_table (fun txn table ->
      for round = 1 to 2000 do
        let asked = Random_expressions.stages () in
        match Query.Aggregate.compile ~vars:(vars None) asked with
        | exception Query.Refused.Refused _ -> ()
        | pipeline -> (
          match computed pipeline with
          | None -> ()
          | Some (formula, fields, column) ->
            let docs = Random_expressions.documents (if round mod 100 = 0 then 1500 else 1 + Random.int 100) in
            same_results counts txn table ~what:(String.concat ", " (List.map show asked)) formula fields column docs)
      done);
  check
    (Printf.sprintf "%d values, and %d that C does not know, %d mistakes, and %d times it stops and %d times it has too much" counts.values counts.odd
       counts.failed counts.pauses counts.parts)
    (counts.values > 50_000 && counts.odd < counts.values && counts.failed > 1000 && counts.pauses > 100 && counts.parts > 100)

(* For some documents alone it is more than there may be. Those are not known, and all the others are. *)
let%test_unit "a gate that has too much of one document" =
  let docs = List.init 300 (fun n -> d [ ("n", Bson.Int n); ("s", Bson.str (String.make (if n mod 7 = 3 then 30_000 else n) 's')) ]) in
  let large = List.length (List.filter (fun doc -> String.length (Codec.encode doc) > 30_000) docs) in
  let front = {|[{"$match": {"$expr": {"$ne": [["$s", "$s"], "$n"]}}}, {"$group": {"_id": {"$add": ["$n", 1]}}}]|} in
  let formula, fields, column = Option.get (computed (Query.Aggregate.compile (stages front))) in
  let counts = Test_formulas.counted () in
  with_table (fun txn table -> same_results counts txn table ~what:front formula fields column docs);
  check (Printf.sprintf "%d of %d are not known" counts.odd (2 * 300)) (counts.odd = large && counts.values = 600 - large)
