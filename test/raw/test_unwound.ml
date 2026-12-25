(* What a $unwind in front of a group makes, where the documents lie: what the random stages of test_fronts.ml do not come to. *)
open Support
open Test_fronts
open Test_calculate

let list l = Bson.array l
let ints n f = list (List.init n (fun k -> f k))

(* OCaml reads such a document once, and not once for each of its elements. *)
let%test_unit "a value of each of very many elements that only OCaml knows" =
  let text k = Bson.str (Printf.sprintf "%04d-03-01" (1900 + (k mod 300))) in
  let docs = List.init 3 (fun n -> d [ ("n", Bson.Int n); ("l", ints 40_000 (fun k -> d [ ("t", text (k + n)) ])) ]) in
  with_table (fun txn table ->
      fill txn table docs;
      let _, odd, _ = ask txn table {|[{"$unwind": "$l"}, {"$group": {"_id": {"$year": {"$toDate": "$l.t"}}, "n": {"$sum": "$n"}}}, {"$sort": {"_id": 1}}]|} in
      check (Printf.sprintf "OCaml was asked for %d" odd) (odd >= 120_000))

(* The first document that has a mistake says which, and in there the first element, whatever is found out first. *)
let%test_unit "the first mistake counts, of a document or of an element" =
  let doc n = d [ ("n", Bson.Int n); ("zero", Int (if n = 700 then 0 else 1)); ("l", ints 5 (fun k -> if n = 690 && k = 3 then Bson.str "none" else Int k)) ] in
  let stages = {|[{"$set": {"y": {"$divide": ["$n", "$zero"]}}}, {"$unwind": "$l"}, {"$set": {"z": {"$abs": "$l"}}}, {"$group": {"_id": "$z"}}]|} in
  with_table (fun txn table ->
      let fails code docs = L.clear txn table; fill txn table docs; let got, _, _ = ask txn table stages in check (Printf.sprintf "it fails with %d" code) (got = Error code) in
      let docs = List.init 1000 doc in
      fails 28765 docs;
      fails 2 (List.filteri (fun n _ -> n <> 690) docs);
      fails 2 (List.rev docs))

let%test_unit "what no value of OCaml's becomes, and what is broken" =
  Random.init 31;
  let failed = ref 0 and answered = ref 0 in
  let stages =
    [ {|[{"$unwind": "$items"}, {"$group": {"_id": "$items.p", "n": {"$sum": "$items.q"}, "all": {"$push": "$items.t"}}}]|};
      {|[{"$unwind": {"path": "$deep", "includeArrayIndex": "x", "preserveNullAndEmptyArrays": true}}, {"$unwind": "$deep.items"}, {"$group": {"_id": "$x", "all": {"$push": "$deep.items"}}}]|};
      {|[{"$unwind": "$l"}, {"$count": "n"}]|} ]
  in
  let asked = List.map (fun json -> Option.get (calculation (Query.Aggregate.compile (Test_fronts.stages json)))) stages in
  with_table (fun txn table ->
      for _ = 1 to 1500 do
        let damaged encoded =
          let b = Bytes.of_string encoded in
          for _ = 0 to Random.int 4 do Bytes.set_uint8 b (4 + Random.int (Bytes.length b - 5)) (match Random.int 3 with 0 -> 0x0c | 1 -> 0 | _ -> Random.int 256) done;
          Bytes.to_string b
        in
        L.clear txn table;
        fill_encoded txn table (List.map (fun doc -> let encoded = Codec.encode doc in if Random.bool () then damaged encoded else encoded) (Random_expressions.documents 8));
        List.iter
          (fun asked ->
            match calculated (scanned txn table) asked with
            | _ -> incr answered
            | exception (Codec.Malformed _ | Query.Refused.Refused _) -> incr failed)
          asked
      done);
  check (Printf.sprintf "%d answers, and %d that fail" !answered !failed) (!answered > 500 && !failed > 500)

let%test_unit "one behind the other, as many as there are" =
  let doc = d [ ("l", list (List.init 2 (fun k -> d [ ("n", Bson.Int k); ("m", list [ Int k; Int 7 ]) ]))) ] in
  let known n =
    let again = String.concat "" (List.init n (fun _ -> {|{"$unwind": "$l"}, |})) in
    let stages = Printf.sprintf {|[%s{"$unwind": "$l.m"}, {"$group": {"_id": "$l.m", "n": {"$sum": "$l.n"}}}]|} again in
    let is_known = Option.is_some (calculation (Query.Aggregate.compile (Test_fronts.stages stages))) in
    if is_known then with_table (fun txn table -> fill txn table (List.init 1000 (fun _ -> doc)); ignore (ask txn table stages));
    is_known
  in
  check "sixteen are, and more are not" (known 1 && known 15 && not (known 16))
