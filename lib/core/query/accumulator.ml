open Refused
open Options

type t = { take : Bson.t -> Bson.t; make : Bson.t -> Fold.t; slide : unit -> Slide.t }

let run e = fun doc -> Expr.run e doc
let no_key = Bson.Document []

(* The [n] of [$firstN] and the like. The key of the group stands for the document that it is computed from. A window has none,
   nor does it round. *)
let size ?vars ~window e =
  let e = Expr.compile ?vars e in
  let of_key (key : Bson.t) =
    let v = Expr.run e (match key with Document _ -> key | _ -> no_key) in
    match Num.to_long v with
    | None when Num.is_number v -> refuse 31109 "Can't coerce out of range value %s to long" (Bson.to_string v)
    | None -> refuse 5787902 "Value for 'n' must be of integral type, but found %s" (Bson.to_string (Fold.or_null v))
    | Some _ when window && Num.to_int64 v = None -> refuse 5787903 "Value for 'n' must be of integral type, but found %s" (Bson.to_string v)
    | Some n when Int64.compare n 0L <= 0 -> refuse 5787908 "'n' must be greater than 0, found %s" (Bson.to_string v)
    | Some n -> Num.clamp n
  in
  if window then Fun.const (of_key no_key) else of_key

(* computes for no more documents than it needs *)
let first n e =
  let value doc = Fold.or_null (Expr.run e doc) in
  let make key =
    let left = ref (n key) and found = Fold.push () in
    { found with add = (fun doc -> if !left > 0 then (decr left; found.add (value doc))) }
  in
  { take = Fun.id; make; slide = (fun () -> Slide.first (n no_key) value ()) }

let last n = Slide.last n Fold.or_null

let alone t =
  let result f () = match f () with Bson.Array (v :: _) -> v | _ -> Null in
  { t with
    make = (fun key -> let f = t.make key in { f with result = result f.result });
    slide = (fun () -> let s = t.slide () in { s with result = result s.result }) }

(* of the documents in an order. What is taken of each is an array: the output, and behind it what the document sorts by *)
let ranked ?vars o n ~last =
  let output = Expr.compile ?vars (need ~missing:5788004 any o "output") in
  let order =
    match need ~missing:5788005 (document ~wrong:10065) o "sortBy" with
    | Document [] -> refuse 9657900 "Value for 'sortBy' must be a non-empty object"
    | v -> Sorter.of_top ?vars v
  in
  let compare (a : Bson.t) (b : Bson.t) = match (a, b) with Array (_ :: a), Array (_ :: b) -> Sorter.compare_keys order a b | _ -> 0 in
  let output_of = function Bson.Array (v :: _) -> v | v -> v in
  let make key =
    let best = if last then Best.make ~later:true (n key) (fun a b -> compare b a) else Best.make (n key) compare in
    { Fold.add = Best.add best; result = (fun () -> Array ((if last then List.rev_map else List.map) output_of (Best.list best))) }
  in
  { take = (fun doc -> Array (Fold.or_null (Expr.run output doc) :: Sorter.key order doc));
    make;
    slide = (fun () -> (if last then Slide.last else Slide.first) ~compare (n no_key) output_of ()) }

let percentiles ?vars op arg =
  let median = op = "$median" in
  let o = read op (if median then [ "input"; "method" ] else [ "input"; "p"; "method" ]) arg ~wrong:(if median then 7436100 else 7429703) in
  let input = Expr.compile ?vars (need any o "input") in
  let share p =
    match Bson.as_float p with
    | Some f when f >= 0. && f <= 1. -> f
    | Some _ -> refuse 7750303 "'p' must be numbers from 0 to 1, not %s" (Bson.to_string p)
    | None -> refuse 7750302 "'p' must be numbers from 0 to 1, not %s" (Bson.to_string p)
  in
  let ps, make =
    if median then ([ 0.5 ], List.hd)
    else
      match constant ?vars 7750300 (need any o "p") with
      | Array (_ :: _ as ps) -> (List.map share ps, fun l -> Bson.Array l)
      | _ -> refuse 7750301 "'p' must be an array of numbers, and not empty"
  in
  if need string o "method" <> "approximate" then refuse 2 "Currently only 'approximate' can be used as a percentile 'method'";
  { take = run input; make = (fun _ -> Fold.percentiles ps make ()); slide = Slide.percentiles ps make }

let compile ?vars ?(window = false) op (arg : Bson.t) =
  let collation = Option.bind vars (fun (v : Vars.t) -> v.collation) in
  let value fold slide = { take = run (Expr.compile ?vars arg); make = (fun _ -> fold ()); slide } in
  let size = size ?vars ~window in
  let input ~wrong f =
    let o = read op [ "input"; "n" ] arg ~wrong ~unknown:5787901 in
    let n = size (need ~missing:5787906 any o "n") in
    f n (Expr.compile ?vars (need ~missing:5787907 any o "input"))
  in
  let several fold slide n e = { take = run e; make = (fun key -> fold (n key) ()); slide = (fun () -> slide (n no_key) ()) } in
  let ranked ~many ~last =
    let o = read op (if many then [ "n"; "output"; "sortBy" ] else [ "output"; "sortBy" ]) arg ~wrong:5788001 ~unknown:5788002 in
    if many then ranked ?vars o (size (need ~missing:5788003 any o "n")) ~last else alone (ranked ?vars o (Fun.const 1) ~last)
  in
  match op with
  | "$sum" -> value Fold.sum Slide.sum
  | "$avg" -> value Fold.average Slide.average
  | "$min" -> value (Fold.min ?collation) (Slide.min ?collation)
  | "$max" -> value (Fold.max ?collation) (Slide.max ?collation)
  | "$stdDevPop" -> value (Fold.deviation ~sample:false) (Slide.deviation ~sample:false)
  | "$stdDevSamp" -> value (Fold.deviation ~sample:true) (Slide.deviation ~sample:true)
  | "$first" -> alone (first (Fun.const 1) (Expr.compile ?vars arg))
  | "$last" -> { (alone (several Fold.last_n last (Fun.const 1) (Expr.compile ?vars arg))) with make = (fun _ -> Fold.last ()) }
  | "$push" -> value Fold.push Slide.push
  | "$addToSet" -> value (Fold.add_to_set ?collation) (Slide.add_to_set ?collation)
  | "$concatArrays" -> value Fold.concat Slide.concat
  | "$setUnion" -> value (Fold.union ?collation) (Slide.union ?collation)
  | "$mergeObjects" -> value Fold.merge (fun () -> refuse 5461500 "$mergeObjects is not supported with a removable window")
  | "$count" ->
    if arg <> Document [] then refuse (if window then 9 else 14) "$count takes no arguments, i.e. $count:{}";
    { take = Fun.id; make = (fun _ -> Fold.count ()); slide = Slide.count }
  | "$firstN" -> input ~wrong:5787801 first
  | "$lastN" -> input ~wrong:5787801 (several Fold.last_n last)
  | "$minN" -> input ~wrong:5787900 (several (Fold.min_n ?collation) (Slide.min_n ?collation))
  | "$maxN" -> input ~wrong:5787900 (several (Fold.max_n ?collation) (Slide.max_n ?collation))
  | "$top" -> ranked ~many:false ~last:false
  | "$topN" -> ranked ~many:true ~last:false
  | "$bottom" -> ranked ~many:false ~last:true
  | "$bottomN" -> ranked ~many:true ~last:true
  | "$median" | "$percentile" -> percentiles ?vars op arg
  | "$accumulator" when not window -> refuse 31264 "$accumulator runs JavaScript, which is not supported"
  | _ -> if window then refuse 9 "Unrecognized window function, %s" op else refuse 15952 "unknown group operator '%s'" op

let of_group ?vars (name, (spec : Bson.t)) =
  match spec with
  | Document ((op, arg) :: others) when Bson.is_operator_key op -> (
    if String.contains name '.' then refuse 40235 "The field name '%s' cannot contain '.'" name;
    if Bson.is_operator_key name then refuse 40236 "The field name '%s' cannot be an operator name" name;
    if others <> [] then refuse 40238 "The field '%s' must specify one accumulator" name;
    match arg with Array _ -> refuse 40237 "The %s accumulator is a unary operator" op | _ -> compile ?vars op arg)
  | _ -> refuse 40234 "The field '%s' must be an accumulator object" name
