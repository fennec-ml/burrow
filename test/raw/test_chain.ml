(* What comes behind a $group, done with the groups where they are, against the same stages one after the other. *)
open Support
open Random_bson

(* a path to something that one of these has, also inside of its values *)
let path_in docs =
  let rec go : Bson.t -> _ = function
    | Document (_ :: _ as fields) when Random.int 4 > 0 -> let name, v = pick fields in name :: go v
    | Array (_ :: _ as l) when Random.int 4 > 0 -> go (pick l)
    | _ -> []
  in
  match go (pick docs) with [] -> "_id" | names -> String.concat "." names

let computed field =
  let field () = Bson.str ("$" ^ field ()) in
  match Random.int 5 with
  | 0 -> d [ ("$add", Bson.array [ field (); Int 1 ]) ]
  | 3 -> let v = field () in d [ ("$cond", Bson.array [ d [ ("$isArray", Bson.array [ v ]) ]; d [ ("$size", v) ]; v ]) ]
  | 1 -> d [ ("$ifNull", Bson.array [ field (); field () ]) ]
  | 2 -> d [ ("$eq", Bson.array [ field (); field () ]) ]
  | _ -> d [ ("$type", field ()) ]

(* one of these stages, for these documents *)
let stage docs =
  let fields = "none" :: "n" :: "_id" :: List.init 6 (fun _ -> path_in docs) in
  let field () = pick fields in
  let computed () = computed field in
  match Random.int 14 with
  | 0 | 1 | 2 -> Random_rows.group ~fields ()
  | 3 ->
    let id = if Random.bool () then computed () else d [ ("p", computed ()); ("q", Bson.str ("$" ^ field ())) ] in
    let folds = [ "$max"; "$first"; "$last"; "$push"; "$addToSet"; "$stdDevPop" ] in
    d [ ("$group", d [ ("_id", id); ("n", d [ ("$sum", Bson.str "$n") ]); ("f0", d [ (pick folds, computed ()) ]) ]) ]
  | 4 | 5 -> d [ ("$match", Random_rows.selector ~fields docs) ]
  | 6 ->
    let asks = ("$expr", d [ (pick [ "$lte"; "$ne" ], Bson.array [ computed (); Bson.str ("$" ^ field ()) ]) ]) in
    let either () = ("$or", Bson.array (List.init 2 (fun _ -> Random_rows.selector ~fields docs))) in
    d [ ("$match", d (asks :: (if Random.bool () then [] else [ either () ]))) ]
  | 7 | 8 ->
    let by = List.init (1 + Random.int 3) (fun _ -> (field (), Bson.Int (pick [ 1; -1 ]))) in
    d [ ("$sort", d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) by)) ]
  | 9 -> d [ ("$limit", Bson.Int (1 + Random.int 20)) ]
  | 10 -> d [ ("$skip", Bson.Int (Random.int 9)) ]
  | 11 -> d [ ("$set", d [ (field (), computed ()); ("new", computed ()) ]) ]
  | 12 -> d [ ("$project", d [ ("_id", if Random.bool () then Int 1 else computed ()); ("new", computed ()); ("n", Int 1) ]) ]
  | _ -> d [ ("$count", Bson.str "n") ]

let compiled ~vars stages = Query.Aggregate.compile ~vars stages
let run ~vars stages docs = Test_calculate.answer (fun () -> Query.Aggregate.run (compiled ~vars stages) (List.to_seq docs))

(* up to so many, each of which gets something *)
let rec behind ~vars docs left =
  if left = 0 || docs = [] then []
  else
    let stage = stage docs in
    match compiled ~vars [ stage ] with
    | exception Query.Refused.Refused _ -> behind ~vars docs left
    | _ -> (
      match run ~vars [ stage ] docs with
      | Error _ -> if Random.int 9 = 0 then [ stage ] else behind ~vars docs left
      | Ok docs -> stage :: behind ~vars docs (left - 1))

(* so many of these were done with the groups as they are, and so many were left for afterwards *)
let done_ = ref 0 and left = ref 0

(* what is written is what OCaml would write *)
let read (raw : Raw.t) =
  let doc = Raw.decode raw in
  check "its bytes" (Raw.document raw = Codec.encode doc);
  doc

let hold release =
  let is_open = ref true in
  fun () -> if !is_open then (is_open := false; release ())

let chained ~(vars : Query.Vars.t) ?(few = 0) come stages =
  let front, by, after = Option.get (Query.Aggregate.grouping (compiled ~vars stages)) in
  let t = Calculate.begin_ ?collation:vars.collation ~matches:(fun _ -> true) (of_group ?collation:vars.collation ~front by) in
  let close = hold (fun () -> Calculate.close t) in
  come t;
  let so_many t = List.length (fst (Query.Aggregate.counted t)) in
  let give rest (found : Chain.found) =
    done_ := !done_ + so_many after - so_many rest;
    left := !left + so_many rest;
    Query.Aggregate.run rest (match found with
       | Made docs -> docs
       | Written batches when Query.Aggregate.is_empty rest -> Seq.concat_map (fun batch -> List.to_seq (List.map read batch)) batches
       | Written batches -> Chain.decoded ?only:(Query.Aggregate.paths rest) batches)
  in
  Test_calculate.answer (fun () -> Chain.go_on ~few ~hold ~pace:ignore ~vars t ~close after ~give)

let same_answer what expected got =
  match (expected, got) with
  | Ok expected, Ok got -> same what ~expected:(Bson.Array expected) ~got:(Bson.Array got)
  | Error a, Error b -> check (Printf.sprintf "%s: %d and %d" what a b) (a = b)
  | Ok _, Error code -> fail (Printf.sprintf "%s is refused with %d" what code)
  | Error code, Ok _ -> fail (Printf.sprintf "%s is not refused with %d" what code)

let counted ~more f =
  done_ := 0;
  left := 0;
  f ();
  check (Printf.sprintf "%d stages are done with groups, and %d are not" !done_ !left) (!done_ > more * !left)

let%test_unit "random stages behind a random group" =
  Random.init 41;
  counted ~more:1 @@ fun () ->
  with_table (fun txn table ->
      for round = 1 to 1200 do
        let vars = vars (pick (None :: None :: collations)) in
        let n = if round mod 50 = 0 then 2000 else 1 + Random.int 60 in
        let docs = if round mod 3 = 0 then List.init (Random.int 60) (fun _ -> document 3) else Random_rows.documents n in
        L.clear txn table;
        Test_calculate.fill txn table docs;
        for _ = 1 to 5 do
          let first = if Random.int 4 = 0 then Test_calculate.random_group () else Random_rows.group () in
          match run ~vars [ first ] docs with
          | Error _ | (exception Query.Refused.Refused _) -> ()
          | Ok found ->
            let stages = first :: behind ~vars found (1 + Random.int 4) in
            same_answer (show (Array stages)) (run ~vars stages docs) (chained ~vars ~few:(pick [ 0; 0; 5 ]) (Test_calculate.scanned txn table) stages)
        done
      done)

(* More than a pile has room for, and more than one call passes over. *)
let%test_unit "very many groups" =
  let n = 30_000 in
  let doc k = d [ ("a", Bson.int (k * 7919 mod n)); ("b", Bson.int (k mod 50)); ("c", Bson.str (string_of_int (k * 31 mod 977))) ] in
  let docs = List.init n doc and vars = vars None in
  let by id outputs = d [ ("$group", d (("_id", id) :: outputs)) ] and stage name v = d [ (name, v) ] in
  let first = by (Bson.str "$a") [ ("n", d [ ("$sum", Bson.str "$b") ]); ("t", d [ ("$first", Bson.str "$c") ]) ] in
  let sort fields = stage "$sort" (d (List.map (fun (name, dir) -> (name, Bson.Int dir)) fields)) in
  let skip k = stage "$skip" (Bson.Int k) and limit k = stage "$limit" (Bson.Int k) and count = stage "$count" (Bson.str "n") in
  let ends = by Bson.Null [ ("n", d [ ("$sum", Bson.Int 1) ]); ("first", d [ ("$first", Bson.str "$_id") ]); ("last", d [ ("$last", Bson.str "$_id") ]) ] in
  let above k = stage "$match" (d [ ("n", d [ ("$gt", Bson.Int k) ]) ]) in
  let all =
    [ [ sort [ ("n", 1) ]; ends ]; [ sort [ ("n", -1); ("_id", 1) ]; limit 10 ]; [ sort [ ("n", 1) ]; skip 11_000; limit 5 ];
      [ sort [ ("t", 1); ("n", -1) ]; limit 5000 ]; [ sort [ ("t", -1) ]; limit 20_000; count ]; [ sort [ ("n", 1) ]; skip 12_345; count ];
      [ skip 9000; limit 3 ]; [ skip 29_995; limit 20 ]; [ skip 40_000; count ]; [ limit 12_000; ends ]; [ above 20; count ]; [ above 40; ends ]; [ above 48 ];
      [ above 30; sort [ ("t", -1); ("n", 1) ]; skip 7000; limit 300 ];
      [ sort [ ("n", 1) ]; skip 100; limit 9000; sort [ ("t", 1) ]; skip 8000; limit 500; ends ] ]
  in
  Test_many.with_tables (Test_many.fill (List.map Codec.encode docs)) (fun txn table _ ->
      let part = records table [ everything ] in
      let shared t =
        let scan = Scan.open_ txn ~records:table (how Never) ~at_once:256 [ part ] in
        Fun.protect ~finally:(fun () -> Scan.close scan) (fun () -> follow ~helpers:3 t scan);
        check "others helped" (Calculate.was_shared t)
      in
      let groups = Result.get_ok (run ~vars [ first ] docs) in
      counted ~more:9 (fun () ->
          List.iter (fun stages ->
              let expected = run ~vars stages groups in
              let as_expected come = same_answer (show (Array stages)) expected (chained ~vars come (first :: stages)) in
              List.iter as_expected [ Test_calculate.scanned txn table; shared ])
            all))

(* Many groups are looked at together, but nobody comes to one that is behind the last one wanted. So what is wrong with that is nobody's mistake. *)
let%test_unit "a mistake behind what is wanted" =
  let vars = vars None and s = Bson.str and docs = List.init 3000 (fun n -> d [ ("a", Bson.int n) ]) in
  let stage name n = d [ (name, Bson.int n) ] and sort dir = d [ ("$sort", d [ ("_id", Bson.int dir) ]) ] in
  let limit = stage "$limit" and skip = stage "$skip" and first = d [ ("$group", d [ ("_id", s "$a") ]) ] in
  let fails n =
    let quotient = d [ ("$divide", Bson.array [ Int 1; d [ ("$subtract", Bson.array [ s "$_id"; Bson.int n ]) ] ]) ] in
    d [ ("$match", d [ ("$expr", d [ ("$gte", Bson.array [ quotient; Int (-1) ]) ]) ]) ]
  in
  (* so many groups are looked at with these stages *)
  let all n =
    [ (3000, [ fails n ]); (3000, [ fails n; d [ ("$count", s "n") ] ]); (3000, [ fails n; sort 1; limit 10 ]); (10, [ fails n; limit 10 ]);
      (13, [ fails n; skip 3; limit 10 ]); (300, [ fails n; limit 300; sort (-1); limit 10 ]); (10, [ limit 10; fails n; sort (-1) ]) ]
  in
  with_table (fun txn table ->
      Test_calculate.fill txn table docs;
      List.iter (fun n ->
          List.iter (fun (seen, stages) ->
              let what = show (Array stages) and stages = first :: stages in
              let answer = chained ~vars (Test_calculate.scanned txn table) stages in
              check what (Result.is_error answer = (n < seen));
              same_answer what (run ~vars stages docs) answer)
            (all n))
        [ 0; 2; 9; 10; 12; 13; 199; 299; 300; 2999 ])

(* An undefined value, which nobody writes any more, is null, and a number of documents does not end with 32 bits. *)
let%test_unit "what a group has can be another type than what it is of" =
  let undefined name = By_hand.element 0x06 name "" and of_ v name = By_hand.of_value v name in
  let vars = vars None and s = Bson.str in
  let four = [ [ undefined "a"; of_ (s "x") "b" ]; [ of_ Bson.Null "a"; undefined "b" ]; [ undefined "b" ]; [ of_ (Bson.int 3) "a"; undefined "b" ] ] in
  let encoded = List.map By_hand.document four in
  let docs = List.map Codec.decode encoded in
  let sum n = d [ ("$sum", Bson.int n) ] in
  let folds = [ ("n", sum 2_000_000_000); ("less", sum (-2)); ("b", d [ ("$first", s "$b") ]); ("c", d [ ("$max", s "$b") ]) ] in
  let by id = d [ ("$group", d (("_id", id) :: folds)) ] and match_ name v = d [ ("$match", d [ (name, v) ]) ] in
  let again = d [ ("$group", d [ ("_id", s "$_id"); ("n", d [ ("$sum", s "$n") ]); ("a", d [ ("$min", s "$_id.a") ]) ]) ] in
  with_table (fun txn table ->
      Test_calculate.fill_encoded txn table encoded;
      List.iter (fun id ->
          List.iter (fun behind ->
              let stages = by id :: behind in
              same_answer (show (Array stages)) (run ~vars stages docs) (chained ~vars (Test_calculate.scanned txn table) stages))
            [ []; [ match_ "n" (d [ ("$gt", Bson.Int64 5_000_000_000L) ]) ]; [ match_ "n" (d [ ("$type", s "long") ]) ]; [ match_ "_id" Null ];
              [ match_ "_id.a" Null ]; [ again ]; [ d [ ("$sort", d [ ("b", Bson.Int 1); ("_id", Int (-1)) ]) ] ] ])
        [ Null; s "$a"; s "$b"; d [ ("a", s "$a") ]; d [ ("a", s "$none") ]; d [ ("a", s "$a"); ("b", s "$b") ]; d [ ("a", s "$a"); ("b", s "$none") ] ])
