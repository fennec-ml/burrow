(* Whoever calculates takes the values of a field in every form that a source can give them in, and the answer is the same: see batch.h. *)
open Support

external recode : Query.Path.t array -> int -> Raw.t list -> int list -> bool -> int -> Burrow_raw.Source.t = "burrow_test_recode_all" "burrow_test_recode"
external close : Burrow_raw.Source.t -> int array = "burrow_test_recode_close"

let names = [| "one for all"; "slots"; "codes"; "doubles"; "whole numbers" |]
let given = Array.make 5 0

(* Often the documents came in the order of one field, so that many of a group follow each other. *)
let documents n =
  let docs = Random_rows.documents n and by = Random_bson.pick [ "a"; "b"; "c" ] in
  if Random.int 3 > 0 then docs else List.stable_sort (fun a b -> Option.compare Bson.compare (Query.Path.get a by) (Query.Path.get b by)) docs

(* C asks for no more documents at once than others can wait for, also of a source that finds each of them somewhere. In every other one there is something
   that only OCaml knows. *)
let%test_unit "documents that are large" =
  let text k = Bson.str (String.make 300_000 'a' ^ string_of_int (k mod 3)) in
  let y v = By_hand.of_value (d [ ("y", v) ]) in
  let encoded = List.init 24 (fun k -> By_hand.(document [ array ([ y (text k); y (Bson.int k) ] @ if k mod 2 = 0 then [ pointer "a" ] else []) "x" ])) in
  let pipeline = Query.Aggregate.compile [ d [ ("$group", d [ ("_id", Bson.str "$x.y"); ("last", d [ ("$last", Bson.str "$x.y") ]) ]) ] ] in
  let by = fst (Option.get (Query.Aggregate.grouping pipeline)) in
  let compiled, outputs = Option.get (Query.Calculation.of_grouping by) in
  let expected = Query.Aggregate.run pipeline (List.to_seq (List.map Codec.decode encoded)) in
  with_table (fun txn table ->
      List.iteri (fun n doc -> L.put txn table (key n) doc) encoded;
      for seed = 1 to 12 do
        let source = recode compiled.fields 0 (all txn table ()) (List.map (fun _ -> 1) encoded) (seed mod 2 = 0) seed in
        let t = Calculate.begin_ ~matches:(fun _ -> true) compiled in
        Calculate.read t source;
        check "the same groups" (List.equal Bson.same expected (List.of_seq (Calculate.groups t by outputs)));
        Calculate.close t;
        ignore (close source)
      done)

let%test_unit "every form of every field, for conditions and groups" =
  Random.init 17;
  let asked = ref 0 and passed = ref 0 and odd = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 250 do
        let docs = documents (if round mod 4 = 0 then 3000 else 1 + Random.int 60) in
        L.clear txn table;
        List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs;
        let raws = all txn table () in
        for _ = 1 to 6 do
          let vars = vars (if Random.bool () then None else Random_bson.pick collations) in
          let collation = vars.collation in
          let selector = if Random.int 4 = 0 then d [] else Random_rows.selector docs and stage = Random_rows.group () in
          let m = Query.Matcher.compile ~vars selector in
          let pipeline = Query.Aggregate.compile ~vars [ stage ] in
          let by = fst (Option.get (Query.Aggregate.grouping pipeline)) in
          (* some do not count, whatever the test says, and some that pass it are known to *)
          let flags = List.map (fun doc -> if Random.int 9 = 0 then 0 else if Random.int 3 = 0 && Query.Matcher.matches m doc then 3 else 1) docs in
          let matching = List.concat (List.map2 (fun doc flags -> if flags land 1 = 1 && Query.Matcher.matches m doc then [ doc ] else []) docs flags) in
          let ask what (compiled : Query.Calculation.t) ~expected result =
            let source = recode compiled.fields compiled.deciding raws flags (Random.bool ()) round in
            let t = Calculate.begin_ ?collation ~matches:(fun raw -> Query.Matcher.matches m (Raw.decode raw)) compiled in
            incr asked;
            Calculate.read t source;
            passed := !passed + Calculate.arrived t;
            odd := !odd + Calculate.odd t;
            check_eq "they counted" ~show:string_of_int ~equal:( = ) ~expected:(List.length matching) ~got:(Calculate.arrived t);
            same (show selector ^ " " ^ what) ~expected:(Array expected) ~got:(Array (result t));
            Calculate.close t;
            Array.iteri (fun form n -> given.(form) <- given.(form) + n) (close source)
          in
          let compiled, outputs = Option.get (Query.Calculation.of_grouping ?collation ~test:(Raw.test m) by) in
          ask (show stage) compiled ~expected:(Query.Aggregate.run pipeline (List.to_seq matching)) (fun t -> List.of_seq (Calculate.groups t by outputs));
          let name = Random_bson.pick Random_rows.fields in
          let path = Query.Path.parse name and in_order = List.sort (Query.Collation.compare collation) in
          let of_values = Option.get (Query.Calculation.of_values ?collation ~test:(Raw.test m) path) in
          ask name of_values ~expected:(in_order (Query.Distinct.values ?collation path (List.to_seq matching))) (fun t -> in_order (List.of_seq (Calculate.values t)))
        done
      done);
  let how_often = String.concat ", " (List.mapi (fun form name -> Printf.sprintf "%s %d" name given.(form)) (Array.to_list names)) in
  check (Printf.sprintf "%d questions, for %d documents, with %d values that C does not know, from %s" !asked !passed !odd how_often)
    (!passed > 50_000 && !odd > 1000 && Array.for_all (fun n -> n > 2000) given)
