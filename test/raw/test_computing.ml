(* Selectors that compute something, which is done where the documents lie: against those of OCaml on one document after the other. *)
open Support
open Test_calculate

(* What comes of a calculation for the documents that a selector lets through, how many those are, and for how many OCaml was asked for all of the selector. *)
let ask ?collation ~matches from (asked : Query.Calculation.t) =
  let doubted = ref 0 in
  let matches raw = incr doubted; matches (Raw.decode raw) in
  let t = Calculate.begin_ ?collation ~matches asked in
  Fun.protect ~finally:(fun () -> odd := !odd + Calculate.odd t; Calculate.close t) (fun () ->
      from t;
      let found = match asked.result with Number -> [] | _ -> documents_of t in
      (found, Calculate.arrived t, !doubted))

let%test_unit "random selectors, in front of a group, of single values and of a number" =
  Random.init 89;
  odd := 0;
  let computed = ref 0 and unknown = ref 0 and failed = ref 0 and same_failure = ref 0 and came = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 12_000 do
        let vars = vars (Random_bson.pick (None :: None :: None :: collations)) in
        let collation = vars.collation in
        let selector = Random_expressions.selector [] 2 in
        match (Query.Matcher.compile ~vars selector, Query.Aggregate.compile ~vars (Random_expressions.stages ())) with
        | exception Query.Refused.Refused _ -> ()
        | matcher, _ when not (Query.Selector.computes (Raw.test matcher)) -> ()
        | matcher, pipeline ->
          let matches = Query.Matcher.matches matcher and test = Raw.test matcher in
          let docs = Random_expressions.documents (if round mod 200 = 0 then 1500 else 1 + Random.int 40) in
          (* in most rounds only those that do not fail *)
          let docs = if Random.int 5 = 0 then docs else List.filter (fun doc -> Result.is_ok (answer (fun () -> matches doc))) docs in
          let passing_ () = Seq.filter matches (List.to_seq docs) in
          L.clear txn table;
          fill txn table docs;
          let from t =
            match Random.int 3 with 0 -> given (all txn table ()) t | 1 -> passing txn (List.map Codec.encode docs) t | _ -> scanned txn table ~test t
          in
          let same what expected (asked : Query.Calculation.t option) ~in_order =
            let what = Printf.sprintf "%s of %s" what (show selector) in
            Option.iter
              (fun (asked : Query.Calculation.t) ->
                if asked.own = 0 then incr unknown else incr computed;
                match (answer (fun () -> (List.of_seq (expected ()), Seq.length (passing_ ()))), answer (fun () -> ask ?collation ~matches from asked)) with
                | Ok (expected, number), Ok (got, arrived, _) ->
                  came := !came + arrived;
                  same what ~expected:(Array expected) ~got:(Array (in_order got));
                  check_eq (what ^ ": so many are let through") ~show:string_of_int ~expected:number ~got:arrived
                | Error expected, Error got -> incr failed; if expected = got then incr same_failure
                | Ok _, Error code -> fail (Printf.sprintf "%s: C refuses it with %d" what code)
                | Error code, Ok _ -> fail (Printf.sprintf "%s: C does not refuse it with %d" what code))
              asked
          in
          let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in
          same "groups" ~in_order:Fun.id
            (fun () -> List.to_seq (Query.Aggregate.run pipeline (passing_ ())))
            (Query.Calculation.of_grouping ?collation ~test ~front by);
          let path = Query.Path.parse (Random_bson.pick [ "s"; "l"; "o.p"; "items.t"; "deep.items.q"; "none" ]) in
          let one v = d [ ("_id", v) ] and seen = Query.Collation.value collation in
          same ("values at " ^ Query.Path.to_string path)
            ~in_order:(fun l -> List.map one (List.sort (fun a b -> Bson.compare (seen a) (seen b)) (ids l)))
            (fun () -> Seq.map one (List.to_seq (Query.Distinct.values ?collation path (passing_ ()))))
            (Query.Calculation.of_values ?collation ~test path);
          same "the number" ~in_order:Fun.id (fun () -> Seq.empty) (Some (Query.Calculation.of_test ?collation test))
      done);
  check
    (Printf.sprintf "%d documents, %d values that C does not know, %d fail, %d of them with the same number, %d of %d that C can do"
       !came !odd !failed !same_failure !computed (!computed + !unknown))
    (!came > 30_000 && !odd > 2000 && !failed > 300 && !same_failure > !failed * 9 / 10 && !computed > 3 * !unknown)

(* The documents themselves, again and again of others, and of some it is known already that they count. *)
let%test_unit "who gets through" =
  Random.init 97;
  odd := 0;
  let asked = ref 0 and through = ref 0 and failed = ref 0 in
  with_table (fun txn table ->
      for _ = 1 to 1500 do
        let vars = vars (Random_bson.pick (None :: None :: None :: collations)) in
        let selector = Random_expressions.selector [] 2 in
        match Query.Matcher.compile ~vars selector with
        | exception Query.Refused.Refused _ -> ()
        | matcher when not (Query.Selector.computes (Raw.test matcher)) -> ()
        | matcher ->
          let matches (raw : Raw.t) = raw.sure || Query.Matcher.matches matcher (Raw.decode raw) in
          let t = Calculate.begin_ ?collation:vars.collation ~matches (Query.Calculation.of_test ?collation:vars.collation (Raw.test matcher)) in
          let sift n =
            L.clear txn table;
            fill txn table (Random_expressions.documents n);
            let some = Random.bool () in
            let known (raw : Raw.t) = { raw with sure = some && Random.bool () && Result.is_ok (answer (fun () -> matches raw)) } in
            let raws = List.map known (all txn table ()) in
            asked := !asked + n;
            match (answer (fun () -> List.filter matches raws), answer (fun () -> Calculate.sift t raws)) with
            | Ok expected, Ok got -> through := !through + List.length got; List.equal ( == ) expected got || fail ("others get through " ^ show selector)
            | Error _, Error _ -> incr failed; false
            | Ok _, Error code -> fail (Printf.sprintf "%s: refused with %d" (show selector) code)
            | Error code, Ok _ -> fail (Printf.sprintf "%s: not refused with %d" (show selector) code)
          in
          (* nobody asks it for more after a mistake *)
          let rec go = function n :: rest -> if sift n then go rest | [] -> () in
          Fun.protect ~finally:(fun () -> odd := !odd + Calculate.odd t; Calculate.close t) (fun () ->
              go (List.init (1 + Random.int 4) (fun _ -> Random_bson.pick [ 0; 1; 5; 40; 100; 300 ])))
      done);
  check
    (Printf.sprintf "%d of %d get through, %d values that C does not know, %d mistakes" !through !asked !odd !failed)
    (!asked > 20_000 && !through > !asked / 10 && !through < !asked * 9 / 10 && !odd < !asked && !failed > 20)

(* It asks OCaml for nothing, neither for a document as a whole nor for what one has. *)
let%test_unit "selectors that C knows" =
  let _, documents, _ = Test_formulas.usual in
  let docs = List.concat (List.init 40 (Fun.const documents)) in
  with_table (fun txn table ->
      fill txn table docs;
      List.iter
        (fun json ->
          let matcher = Query.Matcher.compile (Ejson.of_string json) in
          let matches = Query.Matcher.matches matcher and test = Raw.test matcher in
          let number = List.length (List.filter matches docs) in
          check (json ^ ": some, and not all") (number > 0 && number < List.length docs);
          odd := 0;
          let _, arrived, doubted = ask ~matches (scanned txn table ~test) (Query.Calculation.of_test test) in
          check_eq json ~show:string_of_int ~expected:number ~got:arrived;
          check (json ^ ": C knows all of it") (!odd = 0 && doubted = 0))
        [ {|{"$expr": {"$gt": ["$n", "$m"]}}|}; {|{"s": "paid", "$expr": {"$lt": [{"$multiply": ["$n", 2]}, "$m"]}}|};
          {|{"$or": [{"n": 7}, {"$expr": {"$eq": ["$n", "$m"]}}]}|}; {|{"$nor": [{"n": 7}, {"$expr": {"$eq": ["$n", "$m"]}}]}|};
          {|{"$and": [{"$expr": {"$gt": ["$n", "$m"]}}, {"$or": [{"o.p": 1, "n": {"$gt": 8}}, {"$expr": {"$lt": [{"$add": ["$m", 1]}, "$k"]}}]}]}|};
          {|{"n": {"$gt": 3}, "$expr": {"$gt": [{"$subtract": ["$on", "$at"]}, {"$multiply": ["$m", 10000000]}]}}|} ])

(* What can fail is asked last, wherever it stands, and only of those that pass the rest. *)
let%test_unit "a mistake in a selector" =
  let docs = List.init 3000 (fun n -> d [ ("g", Bson.Int (n mod 7)); ("a", Int n); ("b", Int (if n mod 10 = 9 then 0 else 1)) ]) in
  let group = {|[{"$group": {"_id": "$g", "n": {"$sum": 1}}}]|} in
  let above = {|{"$expr": {"$gt": [{"$divide": ["$a", "$b"]}, 100]}}|} in
  with_table (fun txn table ->
      fill txn table docs;
      let gives json =
        let matcher = Query.Matcher.compile (Ejson.of_string json) in
        let test = Raw.test matcher and matches = Query.Matcher.matches matcher in
        let front, by, _ = Option.get (Query.Aggregate.grouping (Query.Aggregate.compile (Test_fronts.stages group))) in
        answer (fun () -> let _, arrived, _ = ask ~matches (scanned txn table ~test) (Option.get (Query.Calculation.of_grouping ~test ~front by)) in arrived)
      in
      let has n json = check json (gives json = Ok n) and fails json = check json (gives json = Error 2) in
      fails above;
      has 2609 (Printf.sprintf {|{"b": 1, %s|} (String.sub above 1 (String.length above - 1)));
      has 2609 (Printf.sprintf {|{"$and": [%s, {"b": 1}]}|} above);
      has 2909 (Printf.sprintf {|{"$or": [%s, {"b": 0}]}|} above);
      fails (Printf.sprintf {|{"$or": [%s, {"b": 1}]}|} above);
      has 91 (Printf.sprintf {|{"$nor": [%s, {"b": 0}]}|} above))
