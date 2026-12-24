(* Several calculations that go through each document together: each of them finds what it finds alone. *)
open Support
open By_hand
open Test_calculate

(* [give] calls its argument with one batch after the other *)
let together ?collation ?passing asked give =
  let all = List.map (Calculate.begin_ ?collation ~matches:(Fun.const true)) asked and common, sources = Common.for_ asked in
  Fun.protect
    ~finally:(fun () -> List.iter Calculate.close all; Common.close common)
    (fun () ->
      give (fun batch -> Common.give ?passing common batch (fun () -> List.iter2 Calculate.read all sources));
      List.map documents_of all)

let rec in_batches = function
  | [] -> []
  | raws -> let n = Random_bson.pick [ 1; 7; 255; 256; 257; 600 ] in List.filteri (fun k _ -> k < n) raws :: in_batches (List.filteri (fun k _ -> k >= n) raws)

(* the next ones lie where the last ones were, and something else in the end *)
let gone txn encoded give =
  let table = Option.get (L.dbi_open txn "gone" ~create:true) in
  let put docs = List.iteri (fun n doc -> L.put txn table (key n) doc) docs in
  let one batch = put batch; give (List.filteri (fun n _ -> n < List.length batch) (all txn table ())) in
  List.iter one (in_batches encoded);
  put (List.map (fun (raw : Raw.t) -> String.make raw.size '\255') (all txn table ()));
  L.clear txn table

let%test_unit "random groups of random documents" =
  Random.init 53;
  let groups = ref 0 in
  with_table (fun txn table ->
      for round = 1 to 300 do
        let vars = vars (Random_bson.pick (None :: None :: None :: collations)) in
        let n = if round mod 20 = 0 then 900 else Random.int 30 in
        let docs = if Random.bool () then Random_rows.documents n else Random_expressions.documents n in
        let stage () = match Random.int 3 with 0 -> random_group () | 1 -> Random_rows.group () | _ -> Random_expressions.group () in
        let one _ =
          let stage = stage () in
          match compiled ~vars [ stage ] with
          | exception Query.Refused.Refused _ -> None
          | _, None -> None
          | pipeline, Some by -> (
            match Query.Aggregate.run pipeline (List.to_seq docs) with
            | exception Query.Refused.Refused _ -> None
            | expected -> Some (stage, of_group ?collation:vars.collation by, expected))
        in
        let asked = List.filter_map one (List.init (Random.int 7) Fun.id) in
        L.clear txn table;
        fill txn table docs;
        let raws = all txn table () in
        let got how ?passing give =
          let got = together ?collation:vars.collation ?passing (List.map (fun (_, asked, _) -> asked) asked) give in
          groups := List.fold_left (fun n found -> n + List.length found) !groups got;
          List.iter2 (fun (stage, _, expected) got -> same (how ^ show stage) ~expected:(Array expected) ~got:(Array got)) asked got
        in
        got "" (fun give -> List.iter give (in_batches raws));
        got "gone: " ~passing:true (gone txn (List.map Codec.encode docs))
      done);
  check (Printf.sprintf "%d groups" !groups) (!groups > 5_000)

let folds = List.map (fun (name, op, path) -> (name, d [ (op, Bson.str path) ]))
let group id all = d [ ("$group", d (("_id", id) :: folds all)) ]

(* as many as there are of them in one go are more than anybody looks at at once *)
let%test_unit "large documents, and fields that many ask for" =
  let docs = List.init 40 (fun n -> d [ ("n", Bson.int n); ("t", Bson.str (String.make 150_000 (Char.chr (97 + (n mod 20))))); ("k", Bson.int (n mod 3)) ]) in
  let wide = List.init 90 (fun n -> (Printf.sprintf "f%d" n, "$sum", Printf.sprintf "$x%d" n)) in
  let longest = [ ("m", "$max", "$t"); ("l", "$last", "$t") ] and by path = group (Bson.str path) in
  let stages = [ by "$k" longest; group Null [ ("n", "$sum", "$n") ]; by "$t" []; group Null wide; by "$n" [] ] in
  with_table (fun txn table ->
      fill txn table docs;
      let before = Raw.held () in
      let pipelines = List.map (fun stage -> surely (compiled [ stage ])) stages in
      let expected = List.map (fun (pipeline, _) -> Query.Aggregate.run pipeline (List.to_seq docs)) pipelines in
      let is_right what ?passing give =
        let got = together ?passing (List.map (fun (_, by) -> of_group by) pipelines) give in
        List.iter2 (fun expected got -> check what (List.equal Bson.same expected got)) expected got
      in
      is_right "at once" (fun give -> give (all txn table ()));
      is_right "gone" ~passing:true (gone txn (List.map Codec.encode docs));
      check "all of it is given back" (Raw.held () = before))

let%test_unit "one that is damaged" =
  let one = of_value (Bson.int 1) in
  with_table (fun txn table ->
      fill_encoded txn table [ document [ one "a"; one "b" ]; document [ one "a"; element 0x02 "b" (int32 500 ^ "text\000") ] ];
      let asked = List.map (fun stage -> of_group (snd (surely (compiled [ stage ])))) [ group (Bson.str "$a") []; group Null [ ("n", "$sum", "$b") ] ] in
      match together asked (fun give -> give (all txn table ())) with _ -> fail "it is not told" | exception Codec.Malformed _ -> ())
