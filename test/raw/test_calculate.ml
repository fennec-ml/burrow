(* Calculations where the documents lie, against those of OCaml on the documents one after the other. *)
open Support

let calculated ?collation ?(matches = fun _ -> true) source asked result =
  let t = Calculate.begin_ ?collation ~matches asked in
  Fun.protect ~finally:(fun () -> Calculate.close t) (fun () -> if source t then Some (List.of_seq (result t)) else None)

let grouped ?collation ?test ?matches source grouping =
  let asked, outputs = Option.get (Query.Calculation.of_grouping ?collation ?test grouping) in
  calculated ?collation ?matches source asked (fun t -> Calculate.groups t grouping outputs)

let values ?collation ?test ?matches source path =
  calculated ?collation ?matches source (Option.get (Query.Calculation.of_values ?collation ?test path)) Calculate.values

(* nobody has asked yet whether they pass *)
let unasked = List.map (fun (raw : Raw.t) -> { raw with sure = false })
let given raws t = Calculate.give t (unasked raws)

(* in batches that go away, as those of a time series do: others lie there after them *)
let passing txn docs t =
  let table = Option.get (L.dbi_open txn "passing" ~create:true) in
  let rec go = function
    | [] -> L.clear txn table; true
    | docs ->
      L.clear txn table;
      List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) (List.filteri (fun n _ -> n < 7) docs);
      Calculate.give t ~passing:true (unasked (all txn table ())) && go (List.filteri (fun n _ -> n >= 7) docs)
  in
  go docs

let scanned txn table ?(certain = false) t =
  let scan = Scan.open_ txn ~records:table (how Never) ~at_once:256 [ { (records table [ everything ]) with certain } ] in
  Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> Calculate.follow t scan)

let fill txn table docs = List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs

(* with what of it is a grouping, if it reads nothing but fields *)
let compiled ?vars stages = let pipeline = Query.Aggregate.compile ?vars stages in (pipeline, Option.map fst (Query.Aggregate.grouping pipeline))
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
          let got = Option.get (grouped (given raws) by) in
          Gc.compact ();
          same (Printf.sprintf "%d fields, %d sums" fields sums) ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq docs))) ~got:(Array got))
        [ (0, 21); (1, 20); (1, 21); (1, 22); (1, 100); (36, 1); (37, 0); (40, 3); (150, 150) ])

(* a [$group] that reads nothing but fields *)
let random_group () =
  let field () = Bson.String ("$" ^ Random_bson.path ()) in
  let id = match Random.int 5 with 0 -> Bson.Null | 1 -> d [ ("x", field ()); ("y", field ()) ] | _ -> field () in
  let fold n = (Printf.sprintf "f%d" n, d [ (Random_bson.pick [ "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last" ], if Random.int 9 = 0 then Bson.str "$$ROOT" else field ()) ]) in
  d [ ("$group", d (("_id", id) :: ("n", d [ ("$sum", Bson.int (Random_bson.pick [ 1; 2; -3 ])) ]) :: List.init (Random.int 4) fold)) ]

let%test_unit "random groups, and distinct values, of random documents that pass a random selector" =
  Random.init 5;
  let in_c = ref 0 and asked = ref 0 and doubted = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 1000 do
        let vars = vars (Random_bson.pick (None :: None :: collations)) in
        let collation = vars.collation in
        L.clear txn table;
        fill txn table (List.init (if round mod 100 = 0 then 700 else Random.int 12) (fun _ -> Random_bson.document 2));
        let raws = all txn table () in
        let all_docs = List.map Raw.decode raws in
        let compare_with what ~sorted expected got =
          incr asked;
          let compare got =
            incr in_c;
            let by_order a b = Bson.compare (Query.Collation.value collation a) (Query.Collation.value collation b) in
            same what ~expected:(Array (expected ())) ~got:(Array (if sorted then List.sort by_order got else got))
          in
          Option.iter compare got
        in
        for _ = 1 to if round mod 100 = 0 then 5 else 20 do
          let selector = if Random.bool () then Bson.doc [] else Random_bson.selector 2 in
          match Query.Matcher.compile ~vars selector with
          | exception Query.Refused.Refused _ -> ()
          | m ->
            let test = Raw.test m and matching = lazy (List.filter (Query.Matcher.matches m) all_docs) in
            let matches raw = incr doubted; Query.Matcher.matches m (Raw.decode raw) in
            let test, docs = if Random.bool () then (Some test, matching) else (None, lazy all_docs) in
            let from t = match Random.int 3 with 0 -> given raws t | 1 -> passing txn all_docs t | _ -> scanned txn table ~certain:(test = None && Random.bool ()) t in
            let stage = random_group () in
            (match compiled ~vars [ stage ] with
             | exception Query.Refused.Refused _ -> ()
             | _, None -> ()
             | pipeline, Some by ->
               let expected () = Query.Aggregate.run pipeline (List.to_seq (Lazy.force docs)) in
               let what = if test = None then show stage else show selector ^ " " ^ show stage in
               compare_with what ~sorted:false expected (grouped ?collation ?test ~matches from by));
            let path = Random_bson.path () in
            let parsed = Query.Path.parse path in
            compare_with (if test = None then path else show selector ^ " " ^ path) ~sorted:true (fun () -> Query.Distinct.values ?collation parsed (List.to_seq (Lazy.force docs))) (values ?collation ?test ~matches from parsed)
        done
      done);
  check (Printf.sprintf "C did %d of %d, and asked about %d documents" !in_c !asked !doubted) (10 * !in_c > 9 * !asked && !doubted > 100)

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
        same "each once, in the order in which they came" ~expected:(Array (Query.Aggregate.run pipeline (List.to_seq docs))) ~got:(Array (Option.get got))
      in
      List.iter of_field [ "a"; "t" ];
      let expected = List.init 20_011 (fun k -> Bson.int (k * 7919 mod 20_011)) in
      same "their values" ~expected:(Array expected) ~got:(Array (Option.get (values (given (all txn table ())) (Query.Path.parse "a")))))

(* The record of a group with so many folds takes about as much as a chunk has room for, a little more or a little less with its keys. No pipeline asks C for
   so many, but whoever makes a calculation can. *)
let%test_unit "groups that take a megabyte each" =
  let name = Printf.sprintf "k%d" in
  let keys f = List.init 40 (fun k -> (name k, f k)) in
  let folds = List.map (fun kind -> (kind, d [ ("$" ^ kind, Bson.str "$v") ])) [ "sum"; "min"; "max"; "first"; "last" ] in
  let pipeline, by = surely (compiled [ d [ ("$group", d (("_id", d (keys (fun k -> Bson.str ("$" ^ name k)))) :: folds)) ] ]) in
  let asked, outputs = Option.get (Query.Calculation.of_grouping by) in
  let each = Array.length asked.folds and times = 6496 in
  let asked = { asked with folds = Array.concat (List.init times (fun _ -> asked.folds)) } in
  let last : Query.Calculation.output -> Query.Calculation.output = function
    | Sum n -> Sum (n + (each * (times - 1)))
    | Value n -> Value (n + (each * (times - 1)))
    | output -> output
  in
  let docs = List.map (fun size -> d (("v", Bson.int size) :: keys (fun _ -> Bson.str (String.make size 'k')))) [ 240; 1; 2; 1; 240; 3 ] in
  let expected = Query.Aggregate.run pipeline (List.to_seq docs) in
  with_table (fun txn table ->
      fill txn table docs;
      List.iter
        (fun outputs ->
          let got = calculated (given (all txn table ())) asked (fun t -> Calculate.groups t by outputs) in
          check "the same" (List.equal Bson.same expected (Option.get got)))
        [ outputs; List.map last outputs ])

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
      let distinct path =
        let path = Query.Path.parse path in
        let by_order = List.sort Bson.compare in
        let expected = by_order (Query.Distinct.values path (List.to_seq [ small; doc ])) and got = by_order (Option.get (values (given raws) path)) in
        same "distinct" ~expected:(Array expected) ~got:(Array got)
      in
      List.iter distinct [ "l"; "docs.a"; "docs.b"; "texts"; "few"; "docs.no"; "one" ])
