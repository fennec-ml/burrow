(* A calculation that several threads do comes to what it would be with one: the same groups in the same order, to the last bit. *)
open Support
open By_hand

let helpers = 5
let if_worth_it = -1

(* What was written before stays while it is read. *)
let with_tables fill f =
  let dir = Filename.temp_dir "burrow-many" "" in
  let env = L.env_open dir ~map_size:(1 lsl 32) ~max_dbs:4 ~max_readers:10 ~syncs:false in
  let txn = Option.get (L.write env) in
  let table name = Option.get (L.dbi_open txn name ~create:true) in
  let records = table "t" and index = table "i" in
  fill txn records index;
  ignore (L.commit txn);
  let txn = L.read env in
  Fun.protect (fun () -> f txn records index) ~finally:(fun () ->
      L.abort txn;
      L.env_close env;
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Unix.rmdir dir)

let fill encoded txn records _ = List.iteri (fun n doc -> L.put txn records (key n) doc) encoded

type outcome = Groups of string | Raised of exn

(* what comes of it, whether others helped, and how many documents were let through *)
let calculated ?test ?matches ?pace ?(once = how Never) txn records parts (asked : Query.Calculation.t) ~helpers =
  let helpers = if helpers = if_worth_it then None else Some helpers in
  let t = Calculate.begin_ ?pace ~matches:(Option.value matches ~default:(fun _ -> true)) asked in
  Fun.protect ~finally:(fun () -> Calculate.close t) (fun () ->
      let scan = Scan.open_ txn ~records once ~at_once:256 parts in
      let found =
        match Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> follow ?helpers ?test t scan; Scan.documents scan) with
        | read ->
          let all = match asked.result with Number -> [] | _ -> documents_of t in
          let gates = function Some ((formula : Query.Formula.t), _) -> formula.gates | None -> 0 in
          let of_level level gates = List.init (gates + 1) (fun through -> Bson.int (Calculate.arrived ~level ~through t)) in
          let levels = (gates asked.computed - asked.own) :: List.map (fun (level : Query.Calculation.unwound) -> gates level.computed) asked.unwound in
          let through = List.concat (List.mapi of_level levels) in
          Groups (Codec.encode (d [ ("all", Array all); ("arrived", Array through); ("read", Bson.int read) ]))
        | exception ((Codec.Malformed _ | Query.Refused.Refused _ | L.Error _ | Exit) as e) -> Raised e
      in
      (found, Calculate.was_shared t))

let compiled stage = group_of (Query.Aggregate.compile [ stage ])

(* both ways, and says whether others helped *)
let same_both what calculated =
  let alone, _ = calculated ~helpers:0 and shared, others_helped = calculated ~helpers in
  check what (alone = shared);
  others_helped

let selected docs =
  if Random.int 3 = 0 then None else
    match Query.Matcher.compile (Random_rows.selector docs) with m -> Some m | exception Query.Refused.Refused _ -> None

let random_ranges n =
  let at () = Random.int (n + 1) in
  match Random.int 5 with
  | 0 | 1 -> [ everything ]
  | 2 -> let a = at () in [ { Scan.lo = key a; hi = Some (key (a + at ())) } ]
  | 3 -> List.init 7 (fun k -> { Scan.lo = key (k * n / 7); hi = Some (key ((k * n / 7) + (n / 9))) })
  | _ -> List.init n (fun k -> if k mod 2 = 0 then Some { Scan.lo = key k; hi = Some (key k ^ "\000") } else None) |> List.filter_map Fun.id

(* a group of what a test makes up, in both ways; whether others helped is counted *)
let helped = ref 0 and asked = ref 0
let same_group ?test ?matches ?once txn records parts stage =
  Option.iter (fun by ->
      incr asked;
      if same_both (show stage) (calculated ?test ?matches ?once txn records parts (of_group ?test by)) then incr helped)
    (compiled stage)

let counted f =
  helped := 0;
  asked := 0;
  f ();
  check (Printf.sprintf "others helped with %d of %d" !helped !asked) (!helped * 3 > !asked)

let%test_unit "random groups of random rows" =
  Random.init 11;
  counted @@ fun () ->
  let n = 30_000 in
  for _ = 1 to 4 do
    let docs = Random_rows.documents n in
    let some = List.filteri (fun k _ -> k mod 100 = 0) docs in
    with_tables (fill (List.map Codec.encode docs)) (fun txn records _ ->
        for _ = 1 to 15 do
          let m = selected some and parts = [ Support.records ~backwards:(Random.bool ()) records (random_ranges n) ] in
          let matches raw = Query.Matcher.matches (Option.get m) (Raw.decode raw) in
          same_group ?test:(Option.map Raw.test m) ~matches txn records parts (Random_rows.group ())
        done)
  done

(* their bits depend on which numbers were added up at once *)
let%test_unit "sums of what is no number" =
  Random.init 16;
  let number () = Random_bson.pick [ 1.5; 1.5; 1.5; 1.5; infinity; neg_infinity; nan ] in
  let docs = List.init 20_000 (fun _ -> d [ ("a", Bson.int (Random.int 900)); ("b", Bson.Float (number ())) ]) in
  let outputs = [ ("sum", d [ ("$sum", Bson.str "$b") ]); ("mean", d [ ("$avg", Bson.str "$b") ]) ] in
  counted @@ fun () ->
  with_tables (fill (List.map Codec.encode docs)) (fun txn records _ ->
      for n = 1 to 20 do
        let id = if n mod 2 = 0 then Bson.str "$a" else Bson.Null in
        same_group txn records [ Support.records records [ everything ] ] (d [ ("$group", d (("_id", id) :: outputs)) ])
      done)

let%test_unit "the same through an index" =
  Random.init 12;
  counted @@ fun () ->
  let n = 24_000 in
  let number v = Query.Key_codec.encode (Bson.Int v) in
  let entries = List.sort compare (List.init n (fun k -> (number (k * 31 mod 50) ^ number (k * 7919 mod 1000), key k))) in
  let fill txn records index =
    fill (List.map Codec.encode (Random_rows.documents n)) txn records index;
    put_entries txn index entries
  in
  let rec ranges : string list -> Scan.range list = function lo :: hi :: rest -> { lo; hi = Some hi } :: ranges rest | _ -> [] in
  let some times most = ranges (List.sort_uniq compare (List.init (2 * times) (fun _ -> number (Random.int most)))) in
  with_tables fill (fun txn records index ->
      for _ = 1 to 60 do
        let whole = if Random.int 3 = 0 then some 2 50 else [ everything ] and within = some (Random.int 3) 1000 and backwards = Random.bool () in
        let values : Scan.value list = if within = [] then [] else [ { turned = false; within = []; place = None }; { turned = false; within; place = None } ] in
        let run : Scan.run = { table = index; index = true; prefix = 0; ranges = nowhere_inside (if backwards then List.rev whole else whole); values; inside = []; turns = [] } in
        let once = how (if Random.int 9 = 0 then Always else Never) in
        same_group ~once txn records [ { backwards; runs = [ run ]; certain = true; key = None } ] (Random_rows.group ())
      done)

(* so large that a thousand of them are much *)
let large elements = document (elements @ [ of_value (Bson.str (String.make 6000 '.')) "filler" ])

let%test_unit "values that only OCaml knows" =
  Random.init 13;
  counted @@ fun () ->
  for _ = 1 to 8 do
    with_tables (fill (List.init 1200 (fun _ -> large [ Test_calculate.odd_one () "a"; Test_calculate.odd_one () "b" ]))) (fun txn records _ ->
        for _ = 1 to 12 do same_group txn records [ Support.records records [ everything ] ] (Test_calculate.odd_group ()) done)
  done

let%test_unit "what is computed, or fails" =
  Random.init 18;
  counted @@ fun () ->
  let failed = ref 0 in
  for _ = 1 to 3 do
    (* without the few that have very long lists: a key can have the whole document for each element *)
    let docs = List.filter (fun doc -> String.length (Codec.encode doc) < 4000) (Random_expressions.documents 10_000) in
    for _ = 1 to 16 do
      let stage = Random_expressions.group () in
      match Query.Aggregate.compile [ stage ] with
      | exception Query.Refused.Refused _ -> ()
      | pipeline ->
        let fails docs = match Query.Aggregate.run pipeline (List.to_seq docs) with _ -> false | exception Query.Refused.Refused _ -> true in
        (* if some do it is late, when others are already there to help *)
        let docs = List.filteri (fun n doc -> n > 6000 || not (fails [ doc ])) docs in
        if fails docs then incr failed;
        with_tables (fill (List.map Codec.encode docs)) (fun txn records _ -> same_group txn records [ Support.records records [ everything ] ] stage)
    done
  done;
  check (Printf.sprintf "%d fail" !failed) (!failed > 10 && !failed < 40)

(* None of them is grouped, but for that others help just as well. *)
let%test_unit "how many get through" =
  Random.init 20;
  counted @@ fun () ->
  let some = ref 0 and failed = ref 0 in
  for _ = 1 to 3 do
    let docs = List.filter (fun doc -> String.length (Codec.encode doc) < 4000) (Random_expressions.documents 10_000) in
    let left = ref 16 in
    while !left > 0 do
      match Query.Matcher.compile (Random_expressions.selector [] 2) with
      | exception Query.Refused.Refused _ -> ()
      | m when not (Query.Selector.computes (Raw.test m)) -> ()
      | m ->
        let fails doc = match Query.Matcher.matches m doc with _ -> false | exception Query.Refused.Refused _ -> true in
        let docs = List.filteri (fun n doc -> n > 6000 || not (fails doc)) docs in
        let test = Raw.test m and matches raw = Query.Matcher.matches m (Raw.decode raw) in
        decr left;
        incr asked;
        with_tables (fill (List.map Codec.encode docs)) (fun txn records _ ->
            let of_all = calculated ~test ~matches txn records [ Support.records records [ everything ] ] (Query.Calculation.of_test test) in
            (match of_all ~helpers:0 with Groups _, _ -> incr some | Raised _, _ -> incr failed);
            if same_both (show (Query.Matcher.source m)) of_all then incr helped)
    done
  done;
  check (Printf.sprintf "%d have a number, %d fail" !some !failed) (!some > 20 && !failed > 3)

let%test_unit "stages in front of a group" =
  Random.init 19;
  counted @@ fun () ->
  let failed = ref 0 in
  for _ = 1 to 3 do
    let docs = List.filter (fun doc -> String.length (Codec.encode doc) < 4000) (Random_expressions.documents 10_000) in
    let left = ref 16 in
    while !left > 0 do
      let stages = Random_expressions.stages () in
      match Query.Aggregate.compile stages with
      | exception Query.Refused.Refused _ -> ()
      | pipeline -> (
        let front, by, _ = Option.get (Query.Aggregate.grouping pipeline) in
        match Query.Calculation.of_grouping ~front by with
        | None -> ()
        | Some asked_ ->
          let fails docs = match Query.Aggregate.run pipeline (List.to_seq docs) with _ -> false | exception Query.Refused.Refused _ -> true in
          let docs = List.filteri (fun n doc -> n > 6000 || not (fails [ doc ])) docs in
          if fails docs then incr failed;
          decr left;
          incr asked;
          with_tables (fill (List.map Codec.encode docs)) (fun txn records _ ->
              let of_all = calculated txn records [ Support.records records [ everything ] ] asked_ in
              if same_both (String.concat ", " (List.map show stages)) of_all then incr helped))
    done
  done;
  check (Printf.sprintf "%d fail" !failed) (!failed > 10 && !failed < 48)

let%test_unit "a few of very many groups wait for OCaml" =
  counted @@ fun () ->
  with_tables (fill (List.map Codec.encode (Test_calculate.with_few_that_wait 60_000))) (fun txn records _ ->
      for _ = 1 to 3 do same_group txn records [ Support.records records [ everything ] ] Test_calculate.few_wait done)

(* The others are called when most of the work is no longer OCaml's, and that can be so from the beginning, later, or never. At the end a few groups wait. *)
let%test_unit "much for OCaml first, or last" =
  let set = Helpers.most () in
  Helpers.use helpers;
  Fun.protect ~finally:(fun () -> Helpers.use set) @@ fun () ->
  let a_date n = Bson.Date (Int64.of_int (n * 86_400_000)) in
  let sum name e = (name, d [ ("$sum", e) ]) in
  let cond test yes no = d [ ("$cond", Bson.array [ test; yes; no ]) ] in
  let sums = List.init 20 (fun k -> sum (Printf.sprintf "s%d" k) (Bson.str "$b")) in
  let first = ("first", d [ ("$first", cond (d [ ("$lt", Bson.array [ Bson.str "$a"; Bson.int 5 ]) ]) (d [ ("$year", Bson.str "$at") ]) Bson.Null) ]) in
  let by = Option.get (compiled (d [ ("$group", d (("_id", Bson.str "$a") :: sum "sum" (cond (d [ ("$isNumber", Bson.str "$b") ]) (Bson.str "$b") (d [ ("$year", Bson.str "$b") ])) :: first :: sums)) ])) in
  List.iter (fun (is_shared, is_odd) ->
      let one n = Codec.encode (d [ ("a", Bson.int (n mod 9000)); ("b", if is_odd n then a_date n else Bson.Float (float_of_int n /. 7.)); ("at", a_date n) ]) in
      with_tables (fill (List.init 60_000 one)) (fun txn records _ ->
          let calculated = calculated txn records [ Support.records records [ everything ] ] (of_group by) in
          let alone, _ = calculated ~helpers:0 in
          for _ = 1 to 3 do
            let found, others_helped = calculated ~helpers:if_worth_it in
            check "the same" (found = alone);
            check "others have helped" (others_helped || not is_shared)
          done))
    [ (true, fun n -> n < 20_000); (true, fun n -> n >= 40_000); (true, fun n -> n / 10_000 mod 2 = 0); (false, fun _ -> true) ]

(* What a scan has found before anybody knew that there is so much is read again by the others, with what it has looked at and not given. *)
let%test_unit "others help with a scan that has begun" =
  let docs = List.init 30_000 (fun n -> Codec.encode (d [ ("a", Bson.int (n mod 100)); ("b", Bson.int n) ])) in
  let test = Raw.test (Query.Matcher.compile (d [ ("a", d [ ("$lt", Bson.int 33) ]) ])) in
  let by = Option.get (compiled (d [ ("$group", d [ ("_id", Bson.str "$a"); ("sum", d [ ("$sum", Bson.str "$b") ]) ]) ])) in
  with_tables (fill docs) (fun txn records _ ->
      let found begin_ ~helpers =
        let t = Calculate.begin_ ~matches:(fun _ -> true) (of_group ~test by) in
        let scan = Scan.open_ txn ~records (how Never) ~at_once:256 [ Support.records records [ everything ] ] in
        Fun.protect ~finally:(fun () -> Scan.close scan; Calculate.close t) (fun () ->
            begin_ scan;
            Calculate.follow t scan ~begun:true ~helpers;
            check "others help if they can" (Calculate.was_shared t = (helpers > 0));
            (documents_of t, Calculate.arrived t))
      in
      let some most scan = Scan.fill scan (Some test) ~most in
      let expected = found (some 8) ~helpers:0 in
      check "a third of them" (snd expected = 9900);
      List.iter (fun most -> check "the same" (found (some most) ~helpers = expected)) [ 0; 8; max_int ])

let%test_unit "documents that only OCaml can tell of" =
  Random.init 14;
  counted @@ fun () ->
  let docs = Random_rows.documents 20_000 in
  let m = Query.Matcher.compile (d [ ("$or", Bson.array [ d [ ("b", d [ ("$regex", Bson.str "a.*l") ]) ]; d [ ("a", d [ ("$gt", Bson.int 2) ]) ] ]) ]) in
  with_tables (fill (List.map (fun doc -> Codec.encode (d (("b", Bson.str (Random_bson.text ())) :: List.remove_assoc "b" (Bson.fields doc)))) docs)) (fun txn records _ ->
      for _ = 1 to 10 do
        same_group ~test:(Raw.test m) ~matches:(fun raw -> Query.Matcher.matches m (Raw.decode raw)) txn records [ Support.records records [ everything ] ] (Random_rows.group ())
      done)

(* ---- what does not come to an end ------------------------------------------------------------------------------------ *)

let one_group = of_group (Option.get (compiled (d [ ("$group", d [ ("_id", Bson.str "$a"); ("sum", d [ ("$sum", Bson.str "$b") ]) ]) ])))

(* Each is found at another time: when it is decided whether the document counts, when a field is read, when something is computed, and when it gets a key. They
   are close together, often in the same batch, and any of them can be found first: here and there are documents that take long, because they have very many
   fields, or because much of them gets into the key, or because OCaml has to think about them while the others read on. *)
let%test_unit "of several mistakes the first one is told" =
  Random.init 15;
  let year = d [ ("$cond", Bson.array [ d [ ("$isNumber", Bson.str "$b") ]; Bson.str "$b"; d [ ("$year", Bson.str "$b") ] ]) ] in
  let id = d (("a", Bson.str "$a") :: List.init 100 (fun k -> (Printf.sprintf "t%d" k, Bson.str "$t"))) in
  let by = Option.get (compiled (d [ ("$group", d [ ("_id", id); ("sum", d [ ("$sum", year) ]); ("x", d [ ("$first", Bson.str "$x") ]) ]) ])) in
  let a_is op v = d [ ("a", d [ (op, v) ]) ] in
  let test = Raw.test (Query.Matcher.compile (d [ ("$or", Bson.array [ a_is "$lt" (Bson.int 7); a_is "$regex" (Bson.str "a.*l") ]) ])) in
  let later = Bson.str "later" and text size = of_value (Bson.str (String.make size '.')) and b v = of_value v "b" in
  let patience = ref 0. in
  let matches raw = if Bson.get (Raw.decode raw) "a" = Some later then (Unix.sleepf !patience; patience := 0.001; true) else raise Exit in
  let fields = String.concat "" (List.init 20_000 (fun n -> of_value (Bson.int n) "c")) and much = text 200_000 "t" and too_much = text 1_350_000 "t" in
  let slow a = function 0 -> [ a; fields ] | 1 -> [ a; much ] | _ -> [ of_value later "a"; b (Bson.int 1) ] in
  let with_mistake a = function
    | 0 -> [ of_value (Bson.str "in doubt") "a" ]
    | 1 -> [ a; element 0x02 "b" (int32 50_000 ^ "text\000") ]
    | 2 -> [ a; b (Bson.str "text") ]
    | 3 -> [ a; b (Bson.bool true) ]
    | _ -> [ a; too_much ]
  in
  let kind_of : exn -> int = function
    | Exit -> 0
    | Codec.Malformed _ -> 1
    | Query.Refused.Refused (16006, why) -> if String.ends_with ~suffix:"string" why then 2 else 3
    | Query.Refused.Refused (13548, _) -> 4
    | _ -> -1
  in
  (* the first one is so large that the others are called at once, and then there are few in each piece *)
  let n = 2000 and first_one = text 1_100_000 "x" and with_more elements = document (elements @ [ text 2000 "filler" ]) in
  let the_first_is_told ~backwards ?(thinks = 0.001) bad long =
    let first = snd (List.hd bad) in
    let one k =
      let k = if backwards then n - 1 - k else k in
      let a = of_value (Bson.int (k mod 7)) "a" in
      match (List.assoc_opt k bad, List.assoc_opt k long) with
      | Some kind, _ -> with_more (with_mistake a kind)
      | None, Some kind -> document (slow a kind)
      | None, None -> if k = 0 then document [ a; first_one ] else with_more [ a; b (Bson.int k) ]
    in
    with_tables (fill (List.init n one)) (fun txn records _ ->
        let calculated = calculated ~test ~matches txn records [ Support.records ~backwards records [ everything ] ] (of_group ~test by) in
        List.iter (fun helpers ->
            patience := if helpers > 0 then thinks else 0.;
            match calculated ~helpers with
            | Raised e, others_helped ->
              check (Printf.sprintf "%d with %d helpers, and not %s" first helpers (Printexc.to_string e)) (kind_of e = first && others_helped = (helpers > 0))
            | Groups _, _ -> fail "there is one")
          [ 0; helpers; helpers ])
  in
  for _ = 1 to 60 do
    let at = 20 + Random.int 1600 in
    let somewhere () = at + Random.int 300 in
    let bad = List.sort_uniq (fun (n, _) (m, _) -> Int.compare n m) (List.init (2 + Random.int 4) (fun _ -> (somewhere (), Random.int 5))) in
    let some_slow _ = let from = somewhere () and kind = Random.int 3 in List.init (1 + Random.int 8) (fun k -> (from + k, kind)) in
    the_first_is_told ~backwards:(Random.bool ()) bad (List.concat (List.init (Random.int 5) some_slow))
  done;
  (* so long that much of what comes after it has been read, and one that is too much takes the longest *)
  for later = 0 to 4 do the_first_is_told ~backwards:false ~thinks:(if later = 4 then 0.4 else 0.05) [ (100, 1 + (later mod 3)); (130, later) ] [ (99, 2) ] done

let%test_unit "whoever gives up leaves nobody behind" =
  let docs = List.init 40_000 (fun n -> Codec.encode (d [ ("a", Bson.int (n mod 9000)); ("b", Bson.Float (float_of_int n /. 7.)) ])) in
  with_tables (fill docs) (fun txn records _ ->
      let calculated pace = calculated ~pace ~helpers txn records [ Support.records records [ everything ] ] one_group in
      let whole, others_helped = calculated ignore in
      check "others have helped" others_helped;
      for n = 1 to 200 do
        let left = ref (n mod 12) in
        let found, _ = calculated (fun () -> if !left = 0 then raise Exit; decr left) in
        check "it is given up, or it was over by then" (found = Raised Exit || found = whole)
      done;
      let again, _ = calculated ignore in
      check "and it can be done again" (again = whole))

(* each who reads one needs as much memory for its keys as is allowed, so there is one only to help *)
let%test_unit "a group that nobody has room for" =
  let text = String.make 900_000 'a' in
  let of_keys n = d (List.init n (fun k -> (Printf.sprintf "k%d" k, Bson.str "$t"))) in
  let by n = of_group (Option.get (compiled (d [ ("$group", d [ ("_id", of_keys n); ("sum", d [ ("$sum", Bson.str "$c") ]) ]) ]))) in
  let docs = List.init 40 (fun k -> Codec.encode (d [ ("t", Bson.str (text ^ string_of_int (k mod 2))); ("c", Bson.int k) ])) in
  with_tables (fill docs) (fun txn records _ ->
      let calculated by = calculated txn records [ Support.records records [ everything ] ] by ~helpers:1 in
      check "others have helped" (snd (calculated (by 9)));
      match calculated (by 150) with
      | Raised (Query.Refused.Refused (code, _)), _ -> check "too large" (code = 13548)
      | _ -> fail "there is no room for so much")

let%test_unit "an array that nobody has room for" =
  let small = 20_000 in
  let doc k = Codec.encode (d [ ("t", Bson.str (String.make (if k < small then 1 else 2_700_000) 'a' ^ string_of_int k)) ]) in
  with_tables (fill (List.init (small + 40) doc)) (fun txn records _ ->
      let of_first n op =
        let by = of_group (Option.get (compiled (d [ ("$group", d [ ("_id", Bson.Null); ("all", d [ (op, Bson.str "$t") ]) ]) ]))) in
        calculated txn records [ Support.records records [ { Scan.lo = ""; hi = Some (key (small + n)) } ] ] by ~helpers:1
      in
      List.iter
        (fun op ->
          check "others have helped" (match of_first 20 op with Groups _, others_helped -> others_helped | _ -> false);
          check "too large" (match of_first 40 op with Raised (Query.Refused.Refused (146, _)), _ -> true | _ -> false))
        [ "$push"; "$addToSet" ])

let%test_unit "several at the same time" =
  let docs = List.init 60_000 (fun n -> Codec.encode (d [ ("a", Bson.int (n * 7919 mod 9000)); ("b", Bson.Float (float_of_int n /. 7.)) ])) in
  with_tables (fill docs) (fun txn records _ ->
      let calculated ~helpers = let found, _ = calculated txn records [ Support.records records [ everything ] ] one_group ~helpers in found in
      let expected = calculated ~helpers:0 in
      let others = List.init 3 (fun _ -> Domain.spawn (fun () -> List.init 20 (fun _ -> calculated ~helpers))) in
      let mine = List.init 20 (fun _ -> calculated ~helpers) in
      check "each has the same" (List.for_all (fun found -> found = expected) (mine @ List.concat_map Domain.join others)))
