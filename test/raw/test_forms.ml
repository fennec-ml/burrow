(* Whoever calculates takes the values of a field in every form that a source can give them in, and the answer is the same: see batch.h. *)
open Support

external recode : Query.Path.t array -> int -> Raw.t list -> int list -> bool -> int -> Burrow_raw.Source.t = "burrow_test_recode_all" "burrow_test_recode"
external close : Burrow_raw.Source.t -> int array = "burrow_test_recode_close"

let names = [| "one for all"; "slots"; "codes"; "doubles"; "whole numbers" |]
let given = Array.make 5 0

(* What comes of these documents, and how many of them count. [flags] says of each whether it does at all, and whether it is known that it passes the test. *)
let recoded ?collation ~matches (compiled : Query.Calculation.t) raws flags seed =
  let source = recode compiled.fields compiled.deciding raws flags (Random.bool ()) seed in
  let t = Calculate.begin_ ?collation ~matches compiled in
  Fun.protect (fun () -> Calculate.read t source; (documents_of t, Calculate.arrived t, Calculate.odd t))
    ~finally:(fun () -> Calculate.close t; Array.iteri (fun form n -> given.(form) <- given.(form) + n) (close source))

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
  let by = Option.get (group_of pipeline) in
  let compiled = of_group by in
  let expected = Query.Aggregate.run pipeline (List.to_seq (List.map Codec.decode encoded)) in
  with_table (fun txn table ->
      List.iteri (fun n doc -> L.put txn table (key n) doc) encoded;
      for seed = 1 to 12 do
        let source = recode compiled.fields 0 (all txn table ()) (List.map (fun _ -> 1) encoded) (seed mod 2 = 0) seed in
        let t = Calculate.begin_ ~matches:(fun _ -> true) compiled in
        Calculate.read t source;
        check "the same groups" (List.equal Bson.same expected (documents_of t));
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
          let by = Option.get (group_of pipeline) in
          (* some do not count, whatever the test says, and some that pass it are known to *)
          let flags = List.map (fun doc -> if Random.int 9 = 0 then 0 else if Random.int 3 = 0 && Query.Matcher.matches m doc then 3 else 1) docs in
          let matching = List.concat (List.map2 (fun doc flags -> if flags land 1 = 1 && Query.Matcher.matches m doc then [ doc ] else []) docs flags) in
          let ask what compiled ~expected result =
            let got, arrived, unknown = recoded ?collation ~matches:(fun raw -> Query.Matcher.matches m (Raw.decode raw)) compiled raws flags round in
            incr asked;
            passed := !passed + arrived;
            odd := !odd + unknown;
            check_eq "they counted" ~show:string_of_int ~equal:( = ) ~expected:(List.length matching) ~got:arrived;
            same (show selector ^ " " ^ what) ~expected:(Array expected) ~got:(Array (result got))
          in
          let compiled = of_group ?collation ~test:(Raw.test m) by in
          ask (show stage) compiled ~expected:(Query.Aggregate.run pipeline (List.to_seq matching)) Fun.id;
          let name = Random_bson.pick Random_rows.fields in
          let path = Query.Path.parse name and in_order = List.sort (Query.Collation.compare collation) in
          let of_values = Option.get (Query.Calculation.of_values ?collation ~test:(Raw.test m) path) in
          ask name of_values ~expected:(in_order (Query.Distinct.values ?collation path (List.to_seq matching))) (fun docs -> in_order (ids docs))
        done
      done);
  let how_often = String.concat ", " (List.mapi (fun form name -> Printf.sprintf "%s %d" name given.(form)) (Array.to_list names)) in
  check (Printf.sprintf "%d questions, for %d documents, with %d values that C does not know, from %s" !asked !passed !odd how_often)
    (!passed > 50_000 && !odd > 1000 && Array.for_all (fun n -> n > 2000) given)

let%test_unit "every form of every field, for what is computed" =
  Random.init 18;
  let groups = ref 0 and odd = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 1500 do
        let stages = if Random.bool () then [ Random_expressions.group () ] else Random_expressions.stages () in
        let known pipeline =
          let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in
          Option.map (fun asked -> (pipeline, asked)) (Query.Calculation.of_grouping ~front by)
        in
        match known (Query.Aggregate.compile stages) with
        | None | (exception Query.Refused.Refused _) -> ()
        | Some (pipeline, asked) ->
          let run docs = Query.Aggregate.run pipeline (List.to_seq docs) in
          let is_computed doc = match run [ doc ] with _ -> true | exception Query.Refused.Refused _ -> false in
          let docs = List.filter is_computed (Random_expressions.documents (if round mod 100 = 0 then 1200 else 1 + Random.int 40)) in
          L.clear txn table;
          List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs;
          let flags = List.map (fun _ -> if Random.int 9 = 0 then 0 else 1) docs in
          let got, _, unknown = recoded ~matches:(fun _ -> true) asked (all txn table ()) flags round in
          groups := !groups + List.length got;
          odd := !odd + unknown;
          let counted = List.concat (List.map2 (fun doc counts -> if counts = 1 then [ doc ] else []) docs flags) in
          same (String.concat ", " (List.map show stages)) ~expected:(Array (run counted)) ~got:(Array (Test_fronts.behind pipeline got))
      done);
  check (Printf.sprintf "%d groups, %d values that C does not know" !groups !odd) (!groups > 5000 && !odd > 10_000)
