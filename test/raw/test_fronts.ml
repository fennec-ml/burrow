(* Stages in front of a group, which let a document through or make another one of it, done where the documents lie: against those of OCaml on one
   document after the other. *)
open Support
open Test_calculate

let stages json = Option.get (Bson.get_list (Ejson.of_string ("{\"stages\":" ^ json ^ "}")) "stages")
let run pipeline docs = answer (fun () -> Query.Aggregate.run pipeline (List.to_seq docs))
let calculation pipeline = let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in Query.Calculation.of_grouping ~front by

(* what is left to do with the groups *)
let behind pipeline groups = let _, _, rest = Option.get (Query.Aggregate.grouping pipeline) in Query.Aggregate.run rest (List.to_seq groups)

(* what these stages make of the documents that are there, which has to be the same in both ways; and how many values C did not know, and how many
   documents came *)
let ask_all txn table ?(what = "") stages =
  let pipeline = Query.Aggregate.compile stages in
  let t = Calculate.begin_ ~matches:(fun _ -> true) (Option.get (calculation pipeline)) in
  Fun.protect ~finally:(fun () -> Calculate.close t) (fun () ->
      let expected = run pipeline (List.map Raw.decode (all txn table ())) in
      let got = answer (fun () -> scanned txn table t; behind pipeline (documents_of t)) in
      (match (expected, got) with
       | Ok expected, Ok got -> same what ~expected:(Array expected) ~got:(Array got)
       | _ -> check (what ^ " fails, and with this number") (expected = got));
      (got, Calculate.odd t, Calculate.arrived t))

let ask txn table json = ask_all txn table ~what:json (stages json)

(* ---- whatever they are ------------------------------------------------------------------------------------------------------ *)

type counts = { mutable groups : int; mutable failed : int; mutable same_failure : int; mutable not_known : int; mutable known : int; mutable left_out : int }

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
    let stages, pipeline = Query.Aggregate.counted pipeline in
    let come t = List.map (fun (level, through) -> Calculate.arrived ~level ~through t) (Query.Calculation.gates_before front) in
    match (run pipeline counted, answer (fun () -> calculating ?collation ?matches from calculation (fun t -> (behind pipeline (documents_of t), come t)))) with
    | Ok expected, Ok (got, come) ->
      counts.groups <- counts.groups + List.length got;
      same what ~expected:(Array expected) ~got:(Array got);
      let expected = List.filteri (fun k _ -> k <= List.length front) (List.map (fun (_, n) -> !n) stages) in
      check_eq (what ^ ": so many come to each stage") ~show:(fun l -> String.concat " " (List.map string_of_int l)) ~expected ~got:come;
      if List.hd come > List.nth come (List.length front) then counts.left_out <- counts.left_out + 1
    | Error expected, Error got -> counts.failed <- counts.failed + 1; if expected = got then counts.same_failure <- counts.same_failure + 1
    | Ok _, Error code -> fail (Printf.sprintf "%s: C refuses it with %d" what code)
    | Error code, Ok _ -> fail (Printf.sprintf "%s: C does not refuse it with %d" what code))

let%test_unit "random stages in front of a random group" =
  Random.init 53;
  odd := 0;
  let counts = { groups = 0; failed = 0; same_failure = 0; not_known = 0; known = 0; left_out = 0 } in
  with_table (fun txn table ->
      for round = 1 to 5000 do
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
    (Printf.sprintf "%d groups, %d values that C does not know, %d that fail, %d of them with the same number, %d of %d that C can do, %d where some do not get through"
       counts.groups !odd counts.failed counts.same_failure counts.known (counts.known + counts.not_known) counts.left_out)
    (counts.left_out > 200 && counts.groups > 4000 && !odd > 10_000 && counts.failed > 100 && counts.same_failure > counts.failed * 9 / 10 && counts.known > counts.not_known)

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
       {"$group": {"_id": "$s", "n": {"$sum": "$n"}}}]|};
    (* which a selector says *)
    {|[{"$set": {"x": {"$add": ["$n", "$m"]}}}, {"$match": {"x": {"$gt": 9, "$lt": 100}, "s": "paid"}}, {"$group": {"_id": "$x", "n": {"$sum": 1}}}]|};
    {|[{"$set": {"x": {"$add": ["$n", 1]}}}, {"$match": {"$or": [{"x": {"$in": [8, null]}}, {"o.t": "x", "x": {"$ne": 3.25}}]}},
       {"$group": {"_id": "$s", "n": {"$sum": "$x"}}}]|};
    {|[{"$set": {"x": {"a": "$l", "b": {"$multiply": ["$n", 2]}}, "o.p": {"$abs": "$n"}}},
       {"$match": {"x.a": {"$gt": 2}, "x.b": {"$lt": 50}, "o.p": {"$gte": 7}, "o.t": {"$exists": true}, "x.a.0": 3, "x.c": null}},
       {"$group": {"_id": "$s", "n": {"$sum": "$x.b"}}}]|};
    {|[{"$project": {"x": {"$ifNull": ["$z", {"p": "$o", "q": "$l"}]}, "s": 1}}, {"$match": {"x.p.t": "x", "x.q": {"$size": 3}, "n": null, "s": {"$ne": null}}},
       {"$group": {"_id": "$s", "n": {"$sum": "$x.p.p"}}}]|};
    (* between which bounds *)
    {|[{"$bucket": {"groupBy": "$n", "boundaries": [0, 5, 10, 50], "default": "other", "output": {"n": {"$sum": 1}, "m": {"$sum": "$m"}}}}]|};
    {|[{"$set": {"x": {"$multiply": ["$n", 2]}}}, {"$bucket": {"groupBy": {"$add": ["$x", 1]}, "boundaries": [1, 5.5, 15, 1000], "default": 0}}]|} ]

let%test_unit "what C knows" =
  let empty, documents, _ = Test_formulas.usual in
  with_table (fun txn table ->
      fill txn table (empty :: documents);
      List.iter (fun json -> let _, odd, _ = ask txn table json in if odd > 0 then fail (Printf.sprintf "C does not know %d values of %s" odd json)) known)

(* Each value goes where it belongs, whether it is a bound itself or lies between two of them. If there are more of them than C takes OCaml finds the place. *)
let%test_unit "between few bounds, and many" =
  with_table (fun txn table ->
      let number k = Bson.Float (float_of_int k /. 2.) and text k = Bson.str (Printf.sprintf "%05d" k) in
      List.iter
        (fun bounds ->
          fill txn table (d [] :: List.init ((4 * bounds) + 4) (fun k -> d [ ("n", number (k - 2)); ("s", text k) ]));
          let ask by bound more =
            let bucket = d ([ ("groupBy", Bson.str by); ("boundaries", Bson.array (List.init bounds bound)) ] @ more) in
            let got, odd, _ = ask_all txn table [ d [ ("$bucket", bucket) ] ] in
            check (Printf.sprintf "%d bounds: %d values of which C does not know the place" bounds odd) (odd > 0 = (bounds > 600));
            Result.map List.length got
          in
          let even k = Bson.Int (2 * k) in
          check "those between two bounds, and all others" (ask "$n" even [ ("default", Null) ] = Ok bounds);
          ignore (ask "$s" (fun k -> text (3 * k)) [ ("default", Bson.Int 0) ]))
        [ 2; 3; 4; 5; 9; 100; 600; 1500 ];
      let bucket = d [ ("$bucket", d [ ("groupBy", Bson.str "$n"); ("boundaries", Bson.array [ Int 0; Int 5 ]) ]) ] in
      let got, _, _ = ask_all txn table [ bucket ] in
      check "one that is between none" (got = Error 7158303))

let%test_unit "with one that only OCaml knows all are done there" =
  let is_known json = Option.is_some (calculation (Query.Aggregate.compile (stages (Printf.sprintf {|[%s, {"$group": {"_id": "$x"}}]|} json)))) in
  check "this one is known" (is_known {|{"$set": {"x": {"$add": ["$a", 1]}}}|});
  List.iter (fun json -> check json (not (is_known json)))
    [ {|{"$set": {"x": {"$mergeObjects": ["$a", "$b"]}}}|}; {|{"$set": {"y": {"$dateToParts": {"date": "$d"}}}}|};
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
    match column.value [] doc with v -> Some (Test_formulas.bytes_of v) | exception Query.Refused.Refused _ -> None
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

(* ---- what a selector asks of something made -------------------------------------------------------------------------------- *)

(* A selector goes its own way along a path: it looks into arrays, and takes a number for one of the elements, too. An expression makes an array of all that it
   finds there. So each of these conditions is asked at each path behind each of these stages, and what an expression finds there is asked for beside it. *)
let%test_unit "a selector goes its own way in what is made" =
  Random.init 71;
  let values =
    [ "null"; "5"; "7.5"; {|"x"|}; {|{"b": 5}|}; {|{"b": [1, 5]}|}; {|{"b": {"c": 5}}|}; {|{"b": [{"c": 5}, {"c": [5, 6]}]}|}; "[]"; "[5]"; "[1, 7]";
      "[[5], 1]"; {|[{"b": 5}]|}; {|[{"b": [5, 6]}, {"b": 1}]|}; {|[{"c": 1}, 5]|}; {|[{"b": {"c": 5}}, {"b": null}]|}; {|[[{"b": 5}]]|};
      {|{"0": {"b": 5}}|}; "[null]"; {|{"b": null}|}; {|{"b": []}|}; {|[{"x": 5}]|}; {|{"c": 5}|} ]
  in
  let before =
    [ {|{"$set": {"x": "$a"}}|}; {|{"$set": {"x": {"$ifNull": ["$a", 5]}}}|}; {|{"$set": {"x": {"p": "$a", "q": {"$abs": "$n"}}}}|};
      {|{"$set": {"x": {"p": "$a"}}}, {"$set": {"x.p.b": "$n"}}|}; {|{"$set": {"a.x": "$n"}}|}; {|{"$set": {"a.b": {"$add": ["$n", 0]}}}|};
      {|{"$set": {"a.b.c": "$n"}}|}; {|{"$project": {"a.b": 1}}|}; {|{"$unset": "a.b"}|}; {|{"$unset": "a"}|}; {|{"$project": {"a": 1, "x": "$a.b"}}|};
      {|{"$replaceRoot": {"newRoot": {"_id": "$_id", "a": "$a", "x": {"b": "$n"}}}}|}; {|{"$set": {"x": "$$ROOT"}}|} ]
  in
  let paths =
    [ "a"; "a.b"; "a.0"; "a.0.b"; "a.b.c"; "a.b.0"; "a.x"; "x"; "x.b"; "x.0"; "x.0.b"; "x.b.c"; "x.p"; "x.p.b"; "x.p.0"; "x.p.b.c"; "x.q"; "x.a.b"; "n" ]
  in
  let conditions =
    [ "5"; "null"; {|{"$gt": 4}|}; {|{"$lt": 6}|}; {|{"$ne": 5}|}; {|{"$exists": true}|}; {|{"$exists": false}|}; {|{"$size": 1}|}; {|{"$type": "array"}|};
      {|{"$type": "object"}|}; {|{"$type": "int"}|}; {|{"$in": [1, null]}|}; {|{"$nin": [5, "x"]}|}; {|{"$elemMatch": {"b": 5}}|};
      {|{"$elemMatch": {"$gt": 4}}|}; {|{"$not": {"$gt": 4}}|}; {|{"b": 5}|} ]
  in
  let values = None :: List.map (fun json -> Bson.get (Ejson.of_string (Printf.sprintf {|{"v": %s}|} json)) "v") values in
  let number n = if n mod 9 = 4 then Bson.Int (n mod 8) else Float (float_of_int (n mod 17) /. 2.) in
  let doc n v = d (("_id", Bson.Int n) :: ("n", number n) :: Option.to_list (Option.map (fun v -> ("a", v)) v)) in
  let docs = List.mapi doc (List.concat (List.init 4 (Fun.const values))) in
  let counts = { groups = 0; failed = 0; same_failure = 0; not_known = 0; known = 0; left_out = 0 } and results = Test_formulas.counted () in
  odd := 0;
  with_table (fun txn table ->
      fill txn table docs;
      let one n before path condition =
        let asked = stages (Printf.sprintf {|[%s, {"$match": {"%s": %s}}, {"$group": {"_id": "$_id", "v": {"$last": "$%s"}}}]|} before path condition path) in
        let pipeline = Query.Aggregate.compile asked in
        same_groups counts txn table pipeline ~asked docs;
        let same (formula, fields, column) = same_results results txn table ~what:(show (Array asked)) formula fields column docs in
        if n mod 3 = 0 then Option.iter same (computed pipeline)
      in
      let all = List.concat_map (fun before -> List.concat_map (fun path -> List.map (fun condition -> (before, path, condition)) conditions) paths) before in
      List.iteri (fun n (before, path, condition) -> one n before path condition) all);
  (* only of some that are in an array whose documents a stage has changed *)
  let all = counts.known * List.length docs in
  check (Printf.sprintf "%d groups, %d values of %d documents that C does not know, %d that it does not do" counts.groups !odd all counts.not_known)
    (counts.groups > 100_000 && !odd < all / 8 && counts.not_known = 0 && counts.failed = 0);
  check (Printf.sprintf "%d values and gates, %d that C does not know" results.values results.odd) (results.odd < results.values / 8 && results.failed = 0)

let%test_unit "the texts of a selector go by its own collation" =
  let vars = vars (List.hd collations) in
  let asked = stages {|[{"$set": {"x": "$s"}}, {"$match": {"x": "PAID"}}, {"$group": {"_id": null}}]|} in
  let front, by, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile ~vars asked)) in
  let is_known collation = Option.is_some (Query.Calculation.of_grouping ?collation ~front by) in
  check "C has the letters of one" (is_known vars.collation);
  check "and of no other" (not (is_known None))

(* What is much for some of them together is not too much for each, and nobody has to wait for all of them. *)
let%test_unit "a condition that is too much for one document" =
  let list n = Bson.array (List.init n Bson.int) in
  let docs = List.init 70 (fun n -> d [ ("_id", Bson.Int n); ("o", d [ ("l", list (if n = 30 then 300_000 else if n mod 3 = 1 then 60_000 else n)) ]) ]) in
  with_table (fun txn table ->
      fill txn table docs;
      List.iter
        (fun (x, path) ->
          let json = Printf.sprintf {|[{"$set": {"x": %s}}, {"$match": {"%s": {"$ne": -1}}}, {"$group": {"_id": "$_id"}}]|} x path in
          let got, odd, _ = ask txn table json in
          check "all of them" (Result.map List.length got = Ok 70);
          check_eq (x ^ ": one is left to OCaml") ~show:string_of_int ~expected:1 ~got:odd;
          let formula, fields, _ = Option.get (computed (Query.Aggregate.compile (stages json))) in
          let source = Test_formulas.recode fields 0 (all txn table ()) (List.map (Fun.const 1) docs) false 1 in
          let _, pauses, _ = Test_formulas.compute source formula fields None true in
          ignore (Test_formulas.close source);
          check (Printf.sprintf "%s: it stops %d times" x pauses) (pauses > 5))
        [ ({|"$o.l"|}, "x"); ({|{"$ifNull": ["$o.l", 1]}|}, "x"); ({|{"$ifNull": ["$o", 1]}|}, "x.l") ])

(* Of what is in a DBPointer only OCaml knows. *)
let%test_unit "a selector that comes to a DBPointer in something made" =
  let doc n = By_hand.(document [ of_value (Bson.Int n) "_id"; (if n mod 3 = 0 then of_value (Bson.Int n) else object_ [ pointer "a" "p" ]) "o" ]) in
  with_table (fun txn table ->
      fill_encoded txn table (List.init 90 doc);
      List.iter
        (fun x ->
          let json = Printf.sprintf {|[{"$set": {"x": %s}}, {"$match": {"x.p.$id": {"$exists": true}}}, {"$group": {"_id": "$_id"}}]|} x in
          let got, odd, _ = ask txn table json in
          check "those that have one" (Result.map List.length got = Ok 60);
          check_eq (x ^ ": each is left to OCaml") ~show:string_of_int ~expected:60 ~got:odd)
        [ {|"$o"|}; {|{"$ifNull": ["$o", 1]}|} ])

(* For some documents alone it is more than there may be. Those are not known, and all the others are. *)
let%test_unit "a gate that has too much of one document" =
  let docs = List.init 300 (fun n -> d [ ("n", Bson.Int n); ("s", Bson.str (String.make (if n mod 7 = 3 then 30_000 else n) 's')) ]) in
  let large = List.length (List.filter (fun doc -> String.length (Codec.encode doc) > 30_000) docs) in
  let front = {|[{"$match": {"$expr": {"$ne": [["$s", "$s"], "$n"]}}}, {"$group": {"_id": {"$add": ["$n", 1]}}}]|} in
  let formula, fields, column = Option.get (computed (Query.Aggregate.compile (stages front))) in
  let counts = Test_formulas.counted () in
  with_table (fun txn table -> same_results counts txn table ~what:front formula fields column docs);
  check (Printf.sprintf "%d of %d are not known" counts.odd (2 * 300)) (counts.odd = large && counts.values = 600 - large)
