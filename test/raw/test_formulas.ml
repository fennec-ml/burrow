(* What C computes for many documents at once is what Expr.run has for each of them, to the last bit, and where that fails C says that it does not know. *)
open Support
module Formula = Query.Formula

external recode : Query.Path.t array -> int -> Raw.t list -> int list -> bool -> int -> Burrow_raw.Source.t = "burrow_test_recode_all" "burrow_test_recode"
external close : Burrow_raw.Source.t -> int array = "burrow_test_recode_close"
external compute : Burrow_raw.Source.t -> Formula.t -> Query.Path.t array -> Query.Collation.t option -> bool -> string list * int * int = "burrow_test_compute"

let formula exprs =
  let paths = Dynarray.create () in
  let field path =
    match List.find_index (( = ) path) (Dynarray.to_list paths) with Some n -> n | None -> Dynarray.add_last paths path; Dynarray.length paths - 1
  in
  let formula = Option.get (Formula.compile ~field exprs) in
  (formula, Dynarray.to_array paths)

(* a type, and the bytes of a value *)
let bytes_of v = if v == Query.Expr.missing then "\000" else let s = Codec.encode (d [ ("", v) ]) in String.sub s 4 1 ^ String.sub s 6 (String.length s - 7)

let is_odd s = s = "\xa1"

let shown s =
  if s = "\000" then "nothing" else if is_odd s then "odd" else
    let b = Bytes.make (String.length s + 6) '\000' in
    Bytes.set_int32_le b 0 (Int32.of_int (Bytes.length b));
    Bytes.set b 4 s.[0];
    Bytes.blit_string s 1 b 6 (String.length s - 1);
    show (Option.get (Bson.get (Codec.decode (Bytes.to_string b)) ""))

let run e doc = match Query.Expr.run e doc with v -> Some (bytes_of v) | exception Query.Refused.Refused _ -> None

type counts = { mutable values : int; mutable failed : int; mutable odd : int; mutable pauses : int; mutable parts : int }

let counted () = { values = 0; failed = 0; odd = 0; pauses = 0; parts = 0 }

let same_values counts table txn ?collation ?(patient = true) specs docs =
  let vars = vars collation in
  let exprs = List.map (Query.Expr.compile ~vars) specs in
  let made, fields = formula exprs in
  L.clear txn table;
  List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) docs;
  let flags = List.map (fun _ -> if Random.int 9 = 0 then 0 else 1) docs in
  let source = recode fields (Random.int (Array.length fields + 1)) (all txn table ()) flags (Random.bool ()) (Random.bits ()) in
  let got, pauses, parts = compute source made fields vars.collation patient in
  ignore (close source);
  counts.pauses <- counts.pauses + pauses;
  counts.parts <- counts.parts + parts;
  let expected = List.concat (List.map2 (fun doc flag -> if flag = 0 then [] else List.map2 (fun spec e -> (spec, doc, run e doc)) specs exprs) docs flags) in
  check "as many values" (List.compare_lengths expected got = 0);
  List.iter2
    (fun (spec, doc, expected) got ->
      match expected with
      | None -> counts.failed <- counts.failed + 1; if not (is_odd got) then fail (Printf.sprintf "%s of %s fails, and C has %s" (show spec) (show doc) (shown got))
      | Some expected ->
        counts.values <- counts.values + 1;
        if is_odd got then counts.odd <- counts.odd + 1
        else if got <> expected then fail (Printf.sprintf "%s of %s is %s, and C has %s" (show spec) (show doc) (shown expected) (shown got)))
    expected (List.rev got)

let%test_unit "expressions of all kinds" =
  Random.init 19;
  let counts = counted () in
  with_table (fun txn table ->
      for round = 1 to 1000 do
        let docs = Random_expressions.documents (if round mod 100 = 0 then 2000 else 1 + Random.int 100) in
        let collation = if Random.int 3 > 0 then None else Random_bson.pick collations in
        let rec some n =
          if n = 0 then [] else
            let spec = Random_expressions.expression () in
            match Query.Expr.compile ~vars:(vars collation) spec with _ -> spec :: some (n - 1) | exception Query.Refused.Refused _ -> some n
        in
        same_values counts table txn ?collation ~patient:(Random.bool ()) (some (1 + Random.int 4)) docs
      done);
  check (Printf.sprintf "%d values, of which C does not know %d, %d that fail, and %d times it stops and %d times it has too much" counts.values counts.odd counts.failed
      counts.pauses counts.parts)
    (counts.values > 100_000 && counts.pauses > 100 && counts.parts > 100 && counts.odd < counts.values / 2)

(* ---- what C knows ------------------------------------------------------------------------------------------ *)

let expression json = Option.get (Bson.get (Ejson.of_string ("{\"e\":" ^ json ^ "}")) "e")

(* one with everything, some in which another number comes in its place, and one with nothing *)
let usual =
  let on days = Bson.Date (Int64.of_int (1_700_000_000_000 + (days * 86_400_000))) in
  let fields n m =
    [ ("n", n); ("m", m); ("part", Bson.Float 0.75); ("s", Bson.str "paid"); ("on", on 3); ("at", on 1); ("f", Bson.Bool true); ("l", Bson.array [ Int 3; Float 1.5; Null ]);
      ("o", d [ ("p", Int 1); ("t", Bson.str "x") ]) ]
  in
  let numbers = [ Bson.Int 7; Int64 5_000_000_000L; Float 2.25; Decimal128 "19.99" ] in
  (Bson.Document [], List.concat_map (fun n -> List.map (fun m -> d (fields n m)) numbers) numbers, List.map (fun n -> d (fields n (Int 3))) (List.filteri (fun i _ -> i < 3) numbers))

(* Of this C has to know everything, and not ask OCaml, which would be right as well but slow: with numbers of all types, or only with those that are no decimals. *)
let known =
  let dates =
    let in_zone op parts = Printf.sprintf {|{"%s": {%s, "timezone": "%s"}}|} op parts (List.nth Random_expressions.zones (List.length Random_expressions.zones - 1)) in
    [ {|{"$year": "$z"}|}; {|{"$month": ["$on"]}|}; {|{"$dateTrunc": {"date": "$on", "unit": "hour"}}|}; {|{"$dateToString": {"date": "$on"}}|};
      {|{"$dateToString": {"date": "$z", "format": "%z", "onNull": "$s"}}|}; {|{"$dateDiff": {"startDate": "$at", "endDate": "$on", "unit": "hour"}}|};
      {|{"$dateTrunc": {"date": "$on", "unit": "month", "timezone": "-05:30"}}|}; in_zone "$dateToString" {|"date": "$on", "format": "%Y-%m-%d"|};
      in_zone "$dateTrunc" {|"date": "$on", "unit": "week", "binSize": 2, "startOfWeek": "friday"|}; in_zone "$dateDiff" {|"startDate": "$at", "endDate": "$on", "unit": "day"|} ]
    @ List.map (fun op -> in_zone op {|"date": "$on"|}) Random_expressions.parts_of_date
  in
  let all =
    [ {|{"$add": ["$n", "$m", 1]}|}; {|{"$add": ["$on", "$part"]}|}; {|{"$subtract": ["$n", "$m"]}|}; {|{"$subtract": ["$on", "$at"]}|}; {|{"$multiply": ["$n", "$m", 0.5]}|};
      {|{"$divide": ["$n", "$m"]}|}; {|{"$abs": "$n"}|}; {|{"$eq": ["$n", "$m"]}|}; {|{"$ne": ["$s", "open"]}|}; {|{"$gt": ["$n", 5]}|}; {|{"$lt": ["$on", "$at"]}|};
      {|{"$gte": ["$m", "$n"]}|}; {|{"$lte": ["$l", "$o"]}|}; {|{"$cmp": ["$s", "$o.t"]}|}; {|{"$and": ["$f", {"$gt": ["$n", 5]}]}|}; {|{"$or": ["$z", {"$gt": ["$n", 5]}]}|};
      {|{"$not": ["$n"]}|}; {|{"$cond": [{"$eq": ["$s", "paid"]}, "$n", 0]}|}; {|{"$ifNull": ["$z", "$n"]}|};
      {|{"$switch": {"branches": [{"case": {"$gt": ["$n", 100]}, "then": "much"}, {"case": "$f", "then": "$s"}], "default": "none"}}|};
      {|{"$let": {"vars": {"both": {"$add": ["$n", "$m"]}}, "in": {"$multiply": ["$$both", "$$both"]}}}|}; {|{"$type": "$n"}|}; {|{"$isNumber": "$n"}|}; {|{"$isArray": "$l"}|};
      {|{"$bsonSize": "$$ROOT"}|}; {|{"$getField": {"field": "t", "input": "$o"}}|}; {|{"a": "$n", "b": {"$type": "$m"}}|}; {|["$n", "$z", "$s"]|}; Printf.sprintf "[%s]" (String.concat ", " (List.init 101 (Fun.const {|"$n"|})));
      {|{"$arrayElemAt": ["$l", 1]}|};
      {|{"$first": "$l"}|}; {|{"$last": "$l"}|}; {|{"$in": ["$s", ["open", "paid"]]}|}; {|{"$in": ["$z", [null, "x"]]}|}; {|{"$in": ["$n", {"$ifNull": ["$l", []]}]}|}; {|{"$min": ["$n", "$m"]}|}; {|{"$max": ["$n", "$m", "$z"]}|};
      {|"$o.p"|}; {|{"$let": {"vars": {"v": {"$ifNull": ["$o", null]}}, "in": "$$v.t"}}|}; {|{"$ceil": "$n"}|}; {|{"$floor": "$n"}|}; {|{"$round": ["$n", 1]}|}; {|{"$round": "$n"}|};
      {|{"$trunc": ["$n", 1]}|}; {|{"$trunc": "$n"}|}; {|{"$round": ["$n", -1]}|}; {|{"$stdDevPop": ["$n", "$m"]}|}; {|{"$stdDevSamp": ["$n", "$m", 1]}|}; {|{"$mod": ["$n", 3]}|};
      {|{"$add": ["$n", "$z", {"$abs": "$s"}]}|}; {|{"$multiply": ["$z", {"$abs": "$s"}]}|}; {|{"$round": ["$z", {"$abs": "$s"}]}|}; {|{"$atan2": ["$z", {"$abs": "$s"}]}|} ]
    @ dates
  and no_decimals =
    [ {|{"$sum": ["$n", "$m"]}|}; {|{"$avg": ["$n", "$m"]}|}; {|{"$mod": ["$n", "$m"]}|}; {|{"$pow": ["$n", 2]}|}; {|{"$log": ["$n", 2]}|}; {|{"$atan2": ["$n", "$m"]}|} ]
    @ List.map (Printf.sprintf {|{"$%s": "$n"}|}) [ "sqrt"; "exp"; "ln"; "log10"; "sigmoid"; "sin"; "cos"; "tan"; "atan"; "sinh"; "cosh"; "tanh"; "asinh"; "acosh"; "degreesToRadians"; "radiansToDegrees" ]
    @ List.map (Printf.sprintf {|{"$%s": "$part"}|}) [ "asin"; "acos"; "atanh" ]
  in
  let empty, documents, without_decimals = usual in
  List.map (fun e -> (e, empty :: documents)) all @ List.map (fun e -> (e, empty :: without_decimals)) no_decimals

let%test_unit "what C knows" =
  with_table (fun txn table ->
      let one (json, docs) =
        let counts = counted () in
        same_values counts table txn [ expression json ] docs;
        if counts.odd > 0 then fail (Printf.sprintf "C does not know %d of %d values of %s" counts.odd counts.values json)
      in
      List.iter one known)

(* Where a type ends, zeros with a sign, what is no number, and what can stand in place of one: each with each, and with some third one. *)
let%test_unit "where numbers end" =
  Random.init 29;
  let all =
    List.map Bson.int [ 0; 1; -1; 2; -2; 3; 63; 64; 0x7fffffff; -0x80000000 ]
    @ List.map (fun n -> Bson.Int64 n) [ 0L; 1L; -1L; 2L; 0x80000000L; 9007199254740993L; Int64.max_int; Int64.min_int ]
    @ List.map (fun f -> Bson.Float f) [ 0.; -0.; 1.; -1.; 0.5; 2.5; -2.; 63.; 9007199254740992.; 9223372036854775808.; -9223372036854775808.; 1e300; 5e-324; infinity; neg_infinity; nan ]
    @ List.map (fun s -> Bson.Decimal128 s) [ "0"; "-0.0"; "1"; "-1"; "2.5"; "1E+3"; "9223372036854775807"; "9.999999999999999999999999999999999E+6144"; "1E-6176"; "NaN"; "Infinity"; "-Infinity" ]
    @ [ Null; Date 0L; Date Int64.max_int; Date Int64.min_int; Bool true; Bson.str "1"; Bson.array [ Int 1 ] ]
  in
  let docs = List.concat_map (fun n -> List.map (fun m -> d [ ("n", n); ("m", m); ("k", Random_bson.pick all) ]) all) all in
  let is_one_of_all = d [ ("$in", Bson.array [ Bson.str "$n"; d [ ("$literal", Bson.array all) ] ]) ] in
  let of_one = List.map (Printf.sprintf {|{"$%s": ["$n"]}|}) [ "add"; "multiply"; "abs"; "ceil"; "floor"; "round"; "trunc"; "not"; "sum"; "isNumber" ] in
  let of_two =
    List.map (Printf.sprintf {|{"$%s": ["$n", "$m"]}|})
      [ "add"; "multiply"; "subtract"; "divide"; "mod"; "pow"; "log"; "atan2"; "round"; "trunc"; "eq"; "ne"; "lt"; "lte"; "gt"; "gte"; "cmp"; "sum"; "avg"; "min"; "max"; "stdDevPop" ]
  in
  let of_three = List.map (Printf.sprintf {|{"$%s": ["$n", "$m", "$k"]}|}) [ "add"; "multiply"; "cond"; "ifNull"; "and"; "or"; "sum"; "avg"; "min"; "stdDevSamp" ] in
  let that_fail = List.map (fun op -> Printf.sprintf {|{"$%s": [{"$abs": "$n"}, {"$abs": "$m"}]}|} op) [ "add"; "multiply"; "subtract"; "divide"; "mod"; "pow"; "round"; "atan2" ] in
  with_table (fun txn table ->
      let counts = counted () in
      List.iter (fun spec -> same_values counts table txn [ spec ] docs) (is_one_of_all :: List.map expression (of_one @ of_two @ of_three @ that_fail));
      check (Printf.sprintf "%d values, of which C does not know %d, and %d that fail" counts.values counts.odd counts.failed) (counts.odd < counts.values / 5))

(* Doubles with a few digits behind the point, those halfway between two of them, and any others: nearly all of them are known. *)
let%test_unit "to a number of places" =
  Random.init 23;
  let places () = match Random.int 4 with 0 -> Random.int 23 - 2 | 1 -> -Random.int 21 | _ -> Random.int 4 in
  let number () : Bson.t =
    let n = Random.full_int (int_of_float (10. ** float_of_int (Random.int 17))) and unit = 10. ** float_of_int (Random.int 5) in
    let f =
      match Random.int 4 with
      | 0 -> float_of_int n /. unit
      | 1 -> ((float_of_int n *. 10.) +. 5.) /. unit
      | 2 -> float_of_int n *. 0.19 /. unit
      | _ -> Random_numbers.float ()
    in
    match Random.int 9 with
    | 0 -> Int64 (if Random.bool () then Int64.of_int n else Random.bits64 ())
    | 1 -> Int (Random.int 1000 - 500)
    | 2 -> Random_numbers.(decimal (any_decimal ()))
    | _ -> Float (if Random.bool () then f else -.f)
  in
  with_table (fun txn table ->
      let counts = counted () in
      for _ = 1 to 300 do
        let docs = List.init 200 (fun _ -> d [ ("n", number ()) ]) in
        let spec op : Bson.t = d [ (op, Bson.array [ Bson.str "$n"; Int (places ()) ]) ] in
        same_values counts table txn [ spec "$round"; spec "$trunc"; spec "$round"; spec "$trunc" ] docs
      done;
      check (Printf.sprintf "C does not know %d of %d values, and %d fail" counts.odd counts.values counts.failed) (counts.odd < counts.values / 10 && counts.values > 200_000))

let%test_unit "long lists of constants" =
  Random.init 5;
  let counts = counted () in
  let docs = List.init 300 (fun n -> d [ ("n", Bson.Int n); ("s", Bson.str (Printf.sprintf "%c%d" (if n land 1 = 0 then 'K' else 'k') n)); ("l", Bson.array [ Int n ]) ]) in
  let is_in name v count = d [ ("$in", Bson.array [ Bson.str name; Bson.array (List.init count (fun n -> v (3 * n))) ]) ] in
  (* the first two are as long as each other *)
  let of_ count =
    [ is_in "$n" Bson.int count; is_in "$n" (fun n -> Bson.int (n + 1)) count; is_in "$s" (fun n -> Bson.str (Printf.sprintf "k%d" n)) count;
      is_in "$l" (fun n -> Bson.array [ Int n ]) count ]
  in
  with_table (fun txn table ->
      List.iter
        (fun collation -> List.iter (fun count -> same_values counts table txn ?collation (of_ count) docs) [ 1; 6; 7; 32; 33; 90 ])
        [ None; Some (d [ ("locale", Bson.str "en"); ("strength", Int 1) ]) ]);
  check "most of them are known" (counts.odd > 0 && counts.odd < counts.values / 3)

(* as deep as a document can be, and what is made of that is deeper *)
let%test_unit "deep ones" =
  let rec deep n : Bson.t = if n = 0 then Int 1 else if n land 1 = 0 then d [ ("a", deep (n - 1)) ] else Bson.array [ deep (n - 1) ] in
  let counts = counted () in
  let docs = List.map (fun n -> d [ ("v", deep n) ]) [ 1; 60; 197; 198 ] in
  let specs =
    [ {|"$v"|}; {|{"a": "$v"}|}; {|{"$eq": [{"a": "$v"}, {"a": "$v"}]}|}; {|{"$eq": [{"a": {"b": {"c": "$v"}}}, {"a": {"b": {"c": "$v"}}}]}|}; {|{"$gt": [["$v"], ["$v", 1]]}|};
      {|{"$type": {"a": ["$v"]}}|}; {|{"$max": [{"a": {"b": "$v"}}, {"a": {"b": 1}}]}|} ]
  in
  with_table (fun txn table -> same_values counts table txn (List.map expression specs) docs)
