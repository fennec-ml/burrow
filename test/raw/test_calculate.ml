(* Calculations where the documents lie, against those of OCaml on the documents one after the other. *)
open Support
open By_hand

(* so many values only OCaml knew *)
let odd = ref 0

let calculating ?collation ?(matches = fun _ -> true) source asked f =
  let t = Calculate.begin_ ?collation ~matches asked in
  Fun.protect ~finally:(fun () -> odd := !odd + Calculate.odd t; Calculate.close t) (fun () -> source t; f t)

let calculated ?collation ?matches source asked = calculating ?collation ?matches source asked documents_of

let grouped ?collation ?test ?matches source grouping = calculated ?collation ?matches source (of_group ?collation ?test grouping)
let values ?collation ?test ?matches source path = ids (calculated ?collation ?matches source (Option.get (Query.Calculation.of_values ?collation ?test path)))

(* nobody has asked yet whether they pass *)
let unasked = List.map (fun (raw : Raw.t) -> { raw with sure = false })
let given raws t = Calculate.give t (unasked raws)

(* in batches that go away, as those of a time series do: others lie there after them *)
let passing txn encoded t =
  let table = Option.get (L.dbi_open txn "passing" ~create:true) in
  let rec go = function
    | [] -> L.clear txn table
    | encoded ->
      L.clear txn table;
      List.iteri (fun n doc -> L.put txn table (key n) doc) (List.filteri (fun n _ -> n < 7) encoded);
      Calculate.give t ~passing:true (unasked (all txn table ()));
      go (List.filteri (fun n _ -> n >= 7) encoded)
  in
  go encoded

let scanned txn table ?(certain = false) ?test t =
  let scan = Scan.open_ txn ~records:table (how Never) ~at_once:256 [ { (records table [ everything ]) with certain } ] in
  Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> follow ?test t scan)

let fill_encoded txn table = List.iteri (fun n doc -> L.put txn table (key n) doc)
let fill txn table docs = fill_encoded txn table (List.map Codec.encode docs)

(* with what of it is a grouping, if C can do all that it asks for *)
let compiled ?vars stages = let pipeline = Query.Aggregate.compile ?vars stages in (pipeline, group_of pipeline)
let surely (pipeline, by) = (pipeline, Option.get by)

let%test_unit "groups of many fields, with many sums" =
  with_table (fun txn table ->
      let docs = List.init 700 (fun n -> d [ ("a", Bson.Int (n mod 300)); ("b", String (string_of_int (n mod 7))); ("c", Float (float_of_int n)) ]) in
      fill txn table docs;
      let raws = all txn table () in
      let some n from kind = List.init n (fun k -> (Printf.sprintf "%s%d" from k, kind (Bson.String [| "$a"; "$b"; "$c"; "$no" |].(k mod 4)))) in
      let fold k v = d [ ([| "$sum"; "$avg"; "$max"; "$first" |].(k mod 4), v) ] in
      List.iter
        (fun (fields, sums) ->
          let stage = d [ ("$group", d (("_id", if fields = 0 then Bson.Null else Bson.Document (some fields "x" Fun.id)) :: List.mapi (fun k (name, v) -> (name, fold (k / 4) v)) (some sums "y" Fun.id))) ] in
          let pipeline, by = surely (compiled [ stage ]) in
          let got = grouped (given raws) by in
          Gc.compact ();
          same (Printf.sprintf "%d fields, %d sums" fields sums) ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq docs))) ~got:(Array got))
        [ (0, 21); (1, 20); (1, 21); (1, 22); (1, 100); (36, 1); (37, 0); (40, 3); (150, 150) ])

(* as a distinct has them, in any order *)
let same_values what ?collation docs path got =
  let by_order a b = Bson.compare (Query.Collation.value collation a) (Query.Collation.value collation b) in
  same what ~expected:(Array (Query.Distinct.values ?collation (Query.Path.parse path) (List.to_seq docs))) ~got:(Array (List.sort by_order got))

(* a [$group] that reads nothing but fields *)
let random_group () =
  let field () = Bson.String ("$" ^ Random_bson.path ()) in
  let id = match Random.int 5 with 0 -> Bson.Null | 1 -> d [ ("x", field ()); ("y", field ()) ] | _ -> field () in
  let kinds = [ "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last"; "$push"; "$addToSet"; "$stdDevPop"; "$stdDevSamp" ] in
  let fold n = (Printf.sprintf "f%d" n, d [ (Random_bson.pick kinds, if Random.int 9 = 0 then Bson.str "$$ROOT" else field ()) ]) in
  d [ ("$group", d (("_id", id) :: ("n", d [ ("$sum", Bson.int (Random_bson.pick [ 1; 2; -3 ])) ]) :: List.init (Random.int 4) fold)) ]

let%test_unit "random groups, and distinct values, of random documents that pass a random selector" =
  Random.init 5;
  let doubted = ref 0 in
  odd := 0;
  with_table (fun txn table ->
      for round = 1 to 1000 do
        let vars = vars (Random_bson.pick (None :: None :: collations)) in
        let collation = vars.collation in
        L.clear txn table;
        fill txn table (List.init (if round mod 100 = 0 then 700 else Random.int 12) (fun _ -> Random_bson.document 2));
        let raws = all txn table () in
        let all_docs = List.map Raw.decode raws in
        for _ = 1 to if round mod 100 = 0 then 5 else 20 do
          let selector = if Random.bool () then Bson.doc [] else Random_bson.selector 2 in
          match Query.Matcher.compile ~vars selector with
          | exception Query.Refused.Refused _ -> ()
          | m ->
            let test = Raw.test m and matching = lazy (List.filter (Query.Matcher.matches m) all_docs) in
            let matches raw = incr doubted; Query.Matcher.matches m (Raw.decode raw) in
            let test, docs = if Random.bool () then (Some test, matching) else (None, lazy all_docs) in
            let certain = test = None && Random.bool () in
            let from t =
              match Random.int 3 with 0 -> given raws t | 1 -> passing txn (List.map Raw.document raws) t | _ -> scanned txn table ~certain ?test t
            in
            let stage = random_group () in
            (match compiled ~vars [ stage ] with
             | exception Query.Refused.Refused _ -> ()
             | _, None -> ()
             | pipeline, Some by ->
               let what = if test = None then show stage else show selector ^ " " ^ show stage in
               same what ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq (Lazy.force docs)))) ~got:(Array (grouped ?collation ?test ~matches from by)));
            let path = Random_bson.path () in
            same_values (if test = None then path else show selector ^ " " ^ path) ?collation (Lazy.force docs) path (values ?collation ?test ~matches from (Query.Path.parse path))
        done
      done);
  check (Printf.sprintf "C asked about %d documents and %d values" !doubted !odd) (!doubted > 100 && !odd > 1000)

(* ---- what is computed --------------------------------------------------------------------------------------- *)

let answer f = match f () with v -> Ok v | exception Query.Refused.Refused (code, _) -> Error code

let%test_unit "groups by what is computed, with sums of it" =
  Random.init 31;
  let groups = ref 0 and failed = ref 0 and same_failure = ref 0 in
  odd := 0;
  with_table (fun txn table ->
      for round = 1 to 2000 do
        let vars = vars (Random_bson.pick (None :: None :: None :: None :: collations)) in
        let stage = Random_expressions.group () in
        match compiled ~vars [ stage ] with
        | exception Query.Refused.Refused _ -> ()
        | _, None -> fail "C can do these"
        | pipeline, Some by ->
          let run docs = answer (fun () -> Query.Aggregate.run pipeline (List.to_seq docs)) in
          (* in most rounds only those that do not fail *)
          let docs = Random_expressions.documents (if round mod 200 = 0 then 1500 else 1 + Random.int 40) in
          let docs = if Random.int 5 = 0 then docs else List.filter (fun doc -> Result.is_ok (run [ doc ])) docs in
          L.clear txn table;
          fill txn table docs;
          let from t = match Random.int 3 with 0 -> given (all txn table ()) t | 1 -> passing txn (List.map Codec.encode docs) t | _ -> scanned txn table t in
          ( match (run docs, answer (fun () -> grouped ?collation:vars.collation from by)) with
            | Ok expected, Ok got -> groups := !groups + List.length got; same (show stage) ~expected:(Array expected) ~got:(Array got)
            | Error expected, Error got -> incr failed; if expected = got then incr same_failure
            | Ok _, Error code -> fail (Printf.sprintf "C refuses it with %d" code)
            | Error code, Ok _ -> fail (Printf.sprintf "C does not refuse it with %d" code))
      done);
  check (Printf.sprintf "%d groups, %d values that C does not know, %d that fail, %d of them with the same number" !groups !odd !failed !same_failure)
    (!groups > 5000 && !odd > 10_000 && !failed > 100 && !same_failure > !failed * 9 / 10)

(* What is computed once has one column for all that ask for it, and then the next ones have other numbers. *)
let%test_unit "whoever watches it sees all that it holds" =
  with_table (fun txn table ->
      fill txn table (List.init 1000 (fun n -> d [ ("a", Bson.String (Printf.sprintf "%0100d" n)) ]));
      let _, by = surely (compiled [ d [ ("$group", d [ ("_id", Bson.str "$a") ]) ] ]) in
      let before = Raw.held () and seen = ref 0 in
      let t = Calculate.begin_ ~pace:(fun () -> seen := Int.max !seen (Raw.held () - before)) ~matches:(fun _ -> true) (of_group by) in
      scanned txn table t;
      let holds = Raw.held () - before in
      Calculate.close t;
      check (Printf.sprintf "%d of %d bytes" !seen holds) (holds > 100_000 && !seen >= holds))

let%test_unit "the same twice, and then something that C does not know everywhere" =
  let docs = List.init 300 (fun n -> d [ ("g", Bson.Int (n mod 7)); ("a", Int n); ("b", Int (n mod 5)); ("l", Bson.Array [ Int n; Int 1 ]) ]) in
  let last = d [ ("$last", d [ ("$sortArray", d [ ("input", Bson.str "$l"); ("sortBy", Int 1) ]) ]) ] in
  let product = d [ ("$multiply", Bson.Array [ Bson.str "$a"; Bson.str "$b" ]) ] in
  let sometimes = d [ ("$cond", Bson.Array [ d [ ("$gt", Bson.Array [ Bson.str "$b"; Int 2 ]) ]; last; Bson.str "$b" ]) ] in
  with_table (fun txn table ->
      fill txn table docs;
      let sum name e = (name, d [ ("$sum", e) ]) in
      let stage = d [ ("$group", d [ ("_id", Bson.str "$g"); sum "x" product; sum "y" product; sum "z" sometimes; sum "last" last; sum "again" sometimes ]) ] in
      let pipeline, by = surely (compiled [ stage ]) in
      odd := 0;
      same (show stage) ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq docs))) ~got:(Array (grouped (scanned txn table) by));
      check (Printf.sprintf "%d values" !odd) (!odd > 300 && !odd < 600))

(* A mongod computes what a group begins with for its first document only. *)
let%test_unit "what cannot be computed is no mistake in documents that nobody asks for" =
  let docs = List.init 3000 (fun n -> d [ ("g", Int (n mod 700)); ("a", Int n); ("b", Int (if n < 1400 then 1 else 0)); ("l", Bson.Array [ Int n; Int (-n) ]) ]) in
  with_table (fun txn table ->
      fill txn table docs;
      let ask fold e =
        let stage = d [ ("$group", d [ ("_id", Bson.str "$g"); ("v", d [ (fold, e) ]); ("again", d [ ("$first", e) ]); ("n", d [ ("$sum", Bson.Int 1) ]) ]) ] in
        let pipeline, by = surely (compiled [ stage ]) in
        let got = answer (fun () -> Bson.Array (grouped (scanned txn table) by)) in
        check (show stage) (got = answer (fun () -> Bson.Array (Query.Aggregate.run pipeline (List.to_seq docs))));
        got
      in
      let divided a = d [ ("$divide", Bson.Array [ a; Bson.str "$b" ]) ] in
      (* that C computes, and that it leaves to OCaml *)
      List.iter
        (fun e ->
          check "the first ones have one" (Result.is_ok (ask "$first" e));
          List.iter (fun fold -> check fold (ask fold e = Error 2)) [ "$last"; "$sum"; "$max" ])
        [ divided (Bson.str "$a"); divided (d [ ("$reduce", d [ ("input", Bson.str "$l"); ("initialValue", Int 0); ("in", d [ ("$max", Bson.Array [ Bson.str "$$this"; Bson.str "$$value" ]) ]) ]) ]) ];
      (* and if the first document of one group has a mistake it is told *)
      fill txn table (List.mapi (fun n doc -> if n = 650 then d [ ("g", Bson.Int 650); ("a", Int 1); ("b", Int 0) ] else doc) docs);
      let _, by = surely (compiled [ d [ ("$group", d [ ("_id", Bson.str "$g"); ("v", d [ ("$first", divided (Bson.str "$a")) ]) ]) ] ]) in
      check "one of 700" (answer (fun () -> grouped (scanned txn table) by) = Error 2))

(* so that the few that wait for OCaml are far apart *)
let few_wait =
  let sum = d [ ("$reduce", d [ ("input", Bson.str "$l"); ("initialValue", Bson.Int 0); ("in", d [ ("$add", Bson.Array [ Bson.str "$$this"; Bson.str "$$value" ]) ]) ]) ] in
  let rare = d [ ("$eq", Bson.Array [ d [ ("$mod", Bson.Array [ Bson.str "$g"; Int 9000 ]) ]; Int 17 ]) ] in
  d [ ("$group", d [ ("_id", Bson.str "$g"); ("v", d [ ("$first", d [ ("$cond", Bson.Array [ rare; sum; Bson.str "$n" ]) ]) ]); ("last", d [ ("$last", Bson.str "$n") ]) ]) ]

let with_few_that_wait n = List.init n (fun n -> d [ ("g", Bson.Int (n * 7919 mod 30_000)); ("n", Int n); ("l", Bson.Array [ Int n; Int 1 ]) ])

let%test_unit "a few of very many groups wait for OCaml" =
  let docs = with_few_that_wait 40_000 in
  with_table (fun txn table ->
      fill txn table docs;
      let pipeline, by = surely (compiled [ few_wait ]) in
      odd := 0;
      same "groups" ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq docs))) ~got:(Array (grouped (scanned txn table) by));
      check (Printf.sprintf "%d values" !odd) (!odd = 4))

(* ---- what C does not know ---------------------------------------------------------------------------------- *)

let pointer () = By_hand.pointer ~to_:(Random_bson.pick [ "x"; "y" ]) (Random_bson.pick [ "a"; "b" ])

let rec odd_one () : string -> string =
  match Random.int 12 with
  | 0 -> pointer ()
  | 1 -> object_ [ pointer () "p"; of_value (Bson.int (Random.int 2)) "n" ]
  | 2 -> array (List.init (Random.int 4) (fun _ -> odd_one ()))
  | 3 -> object_ [ odd_one () "p"; odd_one () "n" ]
  | 4 -> of_value (Code_with_scope (Random_bson.pick [ "f"; "g" ], [ ("x", Int (Random.int 2)) ]))
  | 5 -> of_value (Symbol (Random_bson.pick [ "a"; "A"; "b" ]))
  | 6 -> of_value (String (Random_bson.pick [ "\xd0\xb6"; "\xd0\x96"; "\xe6\xbc\xa2"; "\xf0\x9f\xa6\x8a"; "e\xcc\x81"; "\xc3\xa9" ]))
  | 7 when Random.int 500 = 0 -> of_value (String (String.make 270_000 'a' ^ Random_bson.pick [ "a"; "A"; "b" ]))
  | 7 -> of_value (String (String.make (300 + Random.int 9) (Random_bson.pick [ 'a'; 'b'; 'c' ]) ^ Random_bson.pick [ "a"; "A"; "b" ]))
  | _ -> of_value (Random_bson.pick [ Bson.int 1; Bson.int 2; Bson.float 1.; Bson.str "a"; Bson.str "A"; Null ])

let odd_field () = Random_bson.pick [ "a"; "a.p"; "a.n"; "a.p.p"; "b"; "b.p"; "a.$id"; "b.p.$ref" ]

let odd_group () =
  let named () = Bson.str ("$" ^ odd_field ()) in
  let id = match Random.int 4 with 0 -> Bson.Null | 1 -> d [ ("x", named ()); ("y", named ()) ] | _ -> named () in
  let fold n =
    let op = Random_bson.pick [ "$sum"; "$min"; "$max"; "$max"; "$first"; "$last"; "$push"; "$addToSet"; "$addToSet" ] in
    let value = if op <> "$sum" && Random.int 9 = 0 then Bson.str "$$ROOT" else named () in
    (Printf.sprintf "f%d" n, if Random.int 3 = 0 then Random_rows.ranked ~value odd_field else d [ (op, value) ])
  in
  d [ ("$group", d (("_id", id) :: List.init (1 + Random.int 4) fold)) ]

let%test_unit "values that only OCaml knows, in the same groups as others" =
  Random.init 6;
  odd := 0;
  with_table (fun txn table ->
      for round = 1 to 300 do
        let vars = vars (Random_bson.pick (None :: collations)) in
        let collation = vars.collation in
        let encoded = List.init (if round mod 50 = 0 then 900 else Random.int 30) (fun _ -> document [ odd_one () "a"; odd_one () "b" ]) in
        L.clear txn table;
        fill_encoded txn table encoded;
        let raws = all txn table () in
        let docs = List.map Raw.decode raws in
        for _ = 1 to 10 do
          let from t = match Random.int 3 with 0 -> given raws t | 1 -> passing txn encoded t | _ -> scanned txn table t in
          let stage = odd_group () and path = Random_bson.pick [ odd_field (); "a.0"; "a.1.p"; "a.p.0" ] in
          let pipeline, by = surely (compiled ~vars [ stage ]) in
          (* a document with two arrays has no place in some orders *)
          (match (answer (fun () -> Query.Aggregate.run pipeline (List.to_seq docs)), answer (fun () -> grouped ?collation from by)) with
          | Ok expected, Ok got -> same (show stage) ~expected:(Array expected) ~got:(Array got)
          | expected, got -> check (show stage) (expected = got));
          same_values path ?collation docs path (values ?collation from (Query.Path.parse path))
        done
      done);
  check (Printf.sprintf "%d values" !odd) (!odd > 40_000)

let%test_unit "a document that is damaged is no less so for a calculation" =
  let broken name = element 0x02 name (int32 500 ^ "text\000") and one = of_value (Bson.int 1) in
  let refused ?(path = "b") docs ops =
    with_table (fun txn table ->
        fill_encoded txn table docs;
        let raws = all txn table () in
        let refused what f = match f () with _ -> fail (what ^ " finds something") | exception Codec.Malformed _ -> () in
        List.iter
          (fun op ->
            let _, by = surely (compiled [ d [ ("$group", d [ ("_id", Bson.Null); ("v", d [ (op, Bson.str ("$" ^ path)) ]) ]) ] ]) in
            refused op (fun () -> grouped (given raws) by))
          ops;
        refused "distinct" (fun () -> values (given raws) (Query.Path.parse path)))
  in
  refused [ document [ one "a" ]; document [ one "a"; broken "b" ] ] [ "$sum"; "$max"; "$last"; "$push"; "$addToSet"; "$stdDevPop" ];
  (* it says that it is longer than it is *)
  let all = document [ one "a"; one "b" ] in
  refused [ all; int32 (String.length all + 1) ^ String.sub all 4 (String.length all - 4) ] [ "$sum"; "$max"; "$last"; "$push"; "$addToSet"; "$stdDevPop" ];
  let inside elements = document [ object_ elements "b" ] in
  refused [ inside [ one "x"; one "y" ]; inside [ one "x"; broken "y" ] ] [ "$max"; "$min"; "$addToSet" ];
  let on_the_way elements = document [ array elements "b" ] in
  refused ~path:"b.x" [ on_the_way [ object_ [ one "x" ] ]; on_the_way [ object_ [ one "x" ]; broken ] ] [ "$max"; "$last" ]

(* Keys that no document could have, for they name the same long text again and again. *)
let%test_unit "a group cannot be by more than MongoDB has room for" =
  let text = String.make 9_000_000 'a' in
  let docs = List.init 3 (fun k -> d [ ("t", Bson.str (text ^ string_of_int (k mod 2))); ("c", Bson.int k) ]) in
  let by n = d [ ("$group", d [ ("_id", d (List.init n (fun k -> (Printf.sprintf "k%d" k, Bson.str "$t")))); ("sum", d [ ("$sum", Bson.str "$c") ]) ]) ] in
  with_table (fun txn table ->
      fill txn table docs;
      let grouped n = let pipeline, by = surely (compiled [ by n ]) in (pipeline, fun () -> grouped (given (all txn table ())) by) in
      let pipeline, got = grouped 5 in
      check "as often as there is room" (List.equal Bson.same (Query.Aggregate.run pipeline (List.to_seq docs)) (got ()));
      match (snd (grouped 15)) () with _ -> fail "there is no room for so much" | exception Query.Refused.Refused (code, _) -> check "too large" (code = 13548))

(* A few documents make a batch, and what is done with them takes more than one call. *)
let%test_unit "large values" =
  Random.init 8;
  let text size = String.init size (fun i -> if i land 1 = 0 then 'a' else 'A') ^ Random_bson.pick [ "a"; "A"; "b" ] in
  let sum = ("sum", d [ ("$sum", Bson.str "$c") ]) and of_ op = (op, d [ ("$" ^ op, Bson.str "$t") ]) in
  let by names folds = d [ ("$group", d (("_id", d (List.map (fun name -> (name, Bson.str "$t")) names)) :: sum :: List.map of_ folds)) ] in
  let ends = d [ ("$group", d [ ("_id", Bson.str "$k"); sum; of_ "min"; of_ "max"; of_ "last"; of_ "first"; of_ "push"; of_ "addToSet" ]) ] in
  with_table (fun txn table ->
      let same_groups ?collation docs stages =
        let vars = vars collation and encoded = List.map Codec.encode docs in
        L.clear txn table;
        fill_encoded txn table encoded;
        List.iter
          (fun from ->
            let same_group stage =
              let pipeline, by = surely (compiled ~vars [ stage ]) in
              check "the same groups" (List.equal Bson.same (Query.Aggregate.run pipeline (List.to_seq docs)) (grouped ?collation:vars.collation from by))
            in
            List.iter same_group stages;
            let path = Query.Path.parse "t" and in_order = List.sort (Query.Collation.compare vars.collation) in
            check "the same values"
              (List.equal Bson.same (in_order (Query.Distinct.values ?collation:vars.collation path (List.to_seq docs))) (in_order (values ?collation:vars.collation from path))))
          [ given (all txn table ()); passing txn encoded; scanned txn table ]
      in
      let docs n size = List.init n (fun k -> d [ ("k", Bson.int (k mod 2)); ("t", Bson.str (text size)); ("c", Bson.int k) ]) in
      let names n = List.init n (Printf.sprintf "k%d") and before = Raw.held () in
      same_groups (docs 30 100_000) [ by (names 9) [ "max" ]; ends ];
      (* their keys are twice as long as they are *)
      same_groups ~collation:(d [ ("locale", Bson.str "de") ]) (docs 4 300_000) [ by (names 3) []; ends ];
      check "nothing is left of that" (Raw.held () = before))

(* Their names have from one digit to five, and of the values some are copied at once, and others are only found again at the end. *)
let%test_unit "arrays that grow" =
  Random.init 23;
  let value k : Bson.t =
    match Random.int 8 with
    | 0 -> Null
    | 1 -> Int (Random.int 50)
    | 2 -> String (String.make (Random.int 30) (Char.chr (97 + (k mod 26))))
    | 3 -> String (String.make (235 + Random.int 30) 'l')
    | 4 -> Object_id (Printf.sprintf "%024x" (k mod 900))
    | _ -> Random_bson.value 2
  in
  let doc k = d (("k", Bson.Int k) :: (if Random.int 9 = 0 then [] else [ ("v", value k) ])) in
  let docs = List.init 23_000 doc in
  let rest n = d [ ("$mod", Bson.Array [ Bson.str "$k"; Int n ]) ] and s = Bson.str in
  let made = d [ ("v", s "$v"); ("k", rest 7) ] in
  let both e = [ ("$push", e); ("$addToSet", e) ] in
  let folds = List.mapi (fun n fold -> (Printf.sprintf "f%d" n, d [ fold ])) (List.concat_map both [ s "$v"; s "$$ROOT"; made; rest 1000 ]) in
  with_table (fun txn table ->
      let encoded = List.map Codec.encode docs in
      fill_encoded txn table encoded;
      let raws = all txn table () and before = Raw.held () in
      List.iter
        (fun id ->
          let pipeline, by = surely (compiled [ d [ ("$group", d (("_id", id) :: folds)) ] ]) in
          let expected = Query.Aggregate.run pipeline (List.to_seq docs) in
          List.iteri (fun n from -> check (Printf.sprintf "%s, %d" (show id) n) (List.equal Bson.same expected (grouped from by)))
            [ given raws; passing txn encoded; scanned txn table ])
        [ Null; rest 3; rest 5000 ];
      check "nothing is left of that" (Raw.held () = before))

(* As much as there is room for, and a byte more. Each element has its type, its name and a zero, and a text its length and another zero. *)
let%test_unit "what one group gathers has an end" =
  let n = 105 and before k = 2 + String.length (string_of_int k) + 5 in
  let left = (100 lsl 20) - List.fold_left (fun size k -> size + before k) ((n - 1) * 1_000_000) (List.init n Fun.id) in
  let text k size = d [ ("t", Bson.str (Printf.sprintf "%03d%s" k (String.make (size - 3) 'a'))) ] in
  let docs = List.init (n - 1) (fun k -> text k 1_000_000) @ [ text (n - 1) left; text (n - 1) (left + 1) ] in
  with_table (fun txn table ->
      fill txn table docs;
      let raws = all txn table () and but k l = List.filteri (fun i _ -> i <> k) l in
      List.iter
        (fun op ->
          let pipeline, by = surely (compiled [ d [ ("$group", d [ ("_id", Bson.Null); ("all", d [ (op, Bson.str "$t") ]) ]) ] ]) in
          let in_c k = answer (fun () -> grouped (given (but k raws)) by) in
          let in_ocaml k = answer (fun () -> Query.Aggregate.run pipeline (List.to_seq (but k docs))) in
          check (op ^ ", as much as there is room for") (match (in_c n, in_ocaml n) with Ok a, Ok b -> List.equal Bson.same a b | _ -> false);
          check (op ^ ", and a byte more") (in_c (n - 1) = Error 146 && in_ocaml (n - 1) = Error 146))
        [ "$push"; "$addToSet" ])

(* What OCaml says of one document can have more bytes than a document. *)
let%test_unit "large values, each in another one, that only OCaml knows" =
  let rec nested n v = if n = 0 then v else d [ ("a", nested (n - 1) v) ] in
  let names = List.init 6 (fun n -> "$x" ^ String.concat "" (List.init (n + 1) (Fun.const ".a"))) in
  let doc = document [ array [ of_value (nested 6 (Bson.str (String.make 14_000_000 'a'))); pointer () ] "x" ] in
  let stage = d [ ("$group", d (("_id", Bson.Null) :: List.mapi (fun n name -> (Printf.sprintf "f%d" n, d [ ("$last", Bson.str name) ])) names)) ] in
  with_table (fun txn table ->
      fill_encoded txn table [ doc ];
      let raws = all txn table () and pipeline, by = surely (compiled [ stage ]) in
      let expected = Query.Aggregate.run pipeline (List.to_seq (List.map Raw.decode raws)) in
      check "the same group" (List.equal Bson.same expected (grouped (given raws) by)))

(* What it knows of them grows, a little with each batch. *)
let%test_unit "very many groups" =
  with_table (fun txn table ->
      let docs = List.init 30_000 (fun k -> d [ ("a", Bson.int (k * 7919 mod 20_011)); ("t", Bson.str (Printf.sprintf "%d of them" (k mod 9973))); ("c", Bson.int k) ]) in
      fill txn table docs;
      let of_field name =
        let stage = d [ ("$group", d [ ("_id", Bson.str ("$" ^ name)); ("sum", d [ ("$sum", Bson.str "$c") ]); ("first", d [ ("$first", Bson.str "$c") ]) ]) ] in
        let pipeline, by = surely (compiled [ stage ]) in
        let got = grouped (scanned txn table ~certain:true) by in
        Gc.compact ();
        same "each once, in the order in which they came" ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq docs))) ~got:(Array got)
      in
      List.iter of_field [ "a"; "t" ];
      let expected = List.init 20_011 (fun k -> Bson.int (k * 7919 mod 20_011)) in
      same "their values" ~expected:(Array expected) ~got:(Array (values (given (all txn table ())) (Query.Path.parse "a"))))

(* The record of a group with so many folds takes about as much as a chunk has room for, a little more or a little less with its keys. No pipeline asks C for
   so many, but whoever makes a calculation can. *)
let%test_unit "groups that take a megabyte each" =
  let name = Printf.sprintf "k%d" in
  let keys f = List.init 40 (fun k -> (name k, f k)) in
  let folds = List.map (fun kind -> (kind, d [ ("$" ^ kind, Bson.str "$v") ])) [ "sum"; "min"; "max"; "first"; "last" ] in
  let pipeline, by = surely (compiled [ d [ ("$group", d (("_id", d (keys (fun k -> Bson.str ("$" ^ name k)))) :: folds)) ] ]) in
  let asked = of_group by and times = 6496 in
  (* the folds so many times, and their values from the first time or from the last one *)
  let many ~from_last (result : Query.Calculation.result) : Query.Calculation.result =
    match result with
    | Groups g ->
      let later = if from_last then Array.length g.folds * (times - 1) else 0 in
      let output : Query.Calculation.output -> Query.Calculation.output = function Sum n -> Sum (n + later) | Value n -> Value (n + later) | output -> output in
      Groups { g with folds = Array.concat (List.init times (fun _ -> g.folds)); outputs = Array.map (fun (name, of_) -> (name, output of_)) g.outputs }
    | Rows _ | Number -> fail "it makes groups"
  in
  let docs = List.map (fun size -> d (("v", Bson.int size) :: keys (fun _ -> Bson.str (String.make size 'k')))) [ 240; 1; 2; 1; 240; 3 ] in
  let expected = Query.Aggregate.run pipeline (List.to_seq docs) in
  with_table (fun txn table ->
      fill txn table docs;
      List.iter
        (fun from_last ->
          let got = calculated (given (all txn table ())) { asked with result = many ~from_last asked.result } in
          check "the same" (List.equal Bson.same expected got))
        [ false; true ])

(* One call does not take all of them. *)
let%test_unit "very many values in a document" =
  let n = 15_000 in
  let numbers f = Bson.array (List.init n (fun k -> f (k * 7919 mod 11_003))) in
  let doc =
    d [ ("one", Bson.int 1); ("l", numbers Bson.int); ("docs", numbers (fun k -> d [ ("a", Bson.int k); ("b", Bson.array [ Bson.int (-k); Bson.str "same" ]) ]));
        ("texts", numbers (fun k -> Bson.str (string_of_int k))); ("few", Bson.array [ Bson.int 1; Bson.array [] ]) ]
  in
  let small = d (List.map (fun name -> (name, Bson.int 7)) [ "l"; "texts"; "one" ]) in
  with_table (fun txn table ->
      fill txn table [ small; doc; small; doc ];
      let raws = all txn table () in
      let distinct path = same_values path [ small; doc ] path (values (given raws) (Query.Path.parse path)) in
      List.iter distinct [ "l"; "docs.a"; "docs.b"; "texts"; "few"; "docs.no"; "one" ])
