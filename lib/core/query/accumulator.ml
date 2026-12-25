open Refused
open Options

type ranking = First_ones | Last_ones | Least_ones | Greatest_ones

type what =
  | Sum of Expr.t
  | Average of Expr.t
  | Min of Expr.t
  | Max of Expr.t
  | First of Expr.t
  | Last of Expr.t
  | Push of Expr.t
  | Add_to_set of Expr.t
  | Deviation_of_all of Expr.t
  | Deviation_of_some of Expr.t
  | Ranked of { ranking : ranking; most : int; order : (Expr.t * int) list; value : Expr.t; single : bool }
  | Shares of { input : Expr.t; shares : float list; single : bool }
  | Other

type t = { what : what; take : Bson.t -> Bson.t; make : Bson.t -> Fold.t; slide : unit -> Slide.t }

let run e = fun doc -> Expr.run e doc
let no_key = Bson.Document []

(* The [n] of [$firstN] and the like. The key of the group stands for the document that it is computed from. A window has none. What is wrong with it is told once
   there is a group, and [known] is one with which nothing is. *)
type size = { of_key : Bson.t -> int; known : int option }

let one = { of_key = Fun.const 1; known = Some 1 }

let size ?vars ~window e =
  let e = Expr.compile ?vars e in
  let of_key (key : Bson.t) =
    let v = Expr.run e (match key with Document _ -> key | _ -> no_key) in
    match (v, Num.to_int64 v) with
    | _, Some n when Int64.compare n 0L <= 0 -> refuse 5787908 "'n' must be greater than 0, found %s" (Bson.to_string v)
    | _, Some n -> Num.clamp n
    | Float _, None when Num.to_long v = None -> refuse 31109 "Can't coerce out of range value %s to long" (Bson.to_string v)
    | _ -> refuse (if Num.is_number v then 5787903 else 5787902) "Value for 'n' must be of integral type, but found %s" (Bson.brief (Fold.or_null v))
  in
  if window then { of_key = Fun.const (of_key no_key); known = None }
  else { of_key; known = (if Option.is_none (Expr.constant e) then None else match of_key no_key with n -> Some n | exception Refused _ -> None) }

let ranked_by ranking n order value = match n.known with Some most -> Ranked { ranking; most; order; value; single = false } | None -> Other

(* computes for no more documents than it needs *)
let first n e =
  let value doc = Fold.or_null (Expr.run e doc) in
  let make key =
    let left = ref (n.of_key key) and found = Fold.push () in
    { found with add = (fun doc -> if !left > 0 then (decr left; found.add (value doc))) }
  in
  (* what fails for another document is no mistake, and nothing does that has not to be computed *)
  let what = if Option.is_some (Expr.names e) then ranked_by First_ones n [] e else Other in
  { what; take = Fun.id; make; slide = (fun () -> Slide.first (n.of_key no_key) value ()) }

let last n = Slide.last n Fold.or_null

let alone t =
  let result f () = match f () with Bson.Array (v :: _) -> v | _ -> Null in
  { t with
    what = (match t.what with Ranked r -> Ranked { r with single = true } | what -> what);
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
    let best = if last then Best.make ~later:true (n.of_key key) (fun a b -> compare b a) else Best.make (n.of_key key) compare in
    { Fold.add = Best.add best; result = (fun () -> Array ((if last then List.rev_map else List.map) output_of (Best.list best))) }
  in
  { what = (match Sorter.parts order with Some parts -> ranked_by (if last then Last_ones else First_ones) n parts output | None -> Other);
    take = (fun doc -> Array (Fold.or_null (Expr.run output doc) :: Sorter.key order doc));
    make;
    slide = (fun () -> (if last then Slide.last else Slide.first) ~compare (n.of_key no_key) output_of ()) }

let percentiles ?vars op arg =
  let median = op = "$median" in
  let o = read op (if median then [ "input"; "method" ] else [ "input"; "p"; "method" ]) arg ~wrong:(if median then 7436100 else 7429703) in
  let input = Expr.compile ?vars (need any o "input") in
  let share p =
    match Bson.as_float p with
    | Some f when Fold.is_share f -> f
    | Some _ -> refuse 7750303 "'p' must be numbers from 0 to 1, not %s" (Bson.brief p)
    | None -> refuse 7750302 "'p' must be numbers from 0 to 1, not %s" (Bson.brief p)
  in
  let ps, make =
    if median then ([ 0.5 ], List.hd)
    else
      match constant ?vars 7750300 (need any o "p") with
      | Array (_ :: _ as ps) -> (List.map share ps, fun l -> Bson.Array l)
      | _ -> refuse 7750301 "'p' must be an array of numbers, and not empty"
  in
  if need string o "method" <> "approximate" then refuse 2 "Currently only 'approximate' can be used as a percentile 'method'";
  { what = Shares { input; shares = ps; single = median }; take = run input; make = (fun _ -> Fold.percentiles ps make ()); slide = Slide.percentiles ps make }

let compile ?vars ?(window = false) op (arg : Bson.t) =
  let collation = Option.bind vars (fun (v : Vars.t) -> v.collation) in
  let values what fold slide = let e = Expr.compile ?vars arg in { what = what e; take = run e; make = (fun _ -> fold ()); slide } in
  let value = values (Fun.const Other) in
  let size = size ?vars ~window in
  let input ~wrong f =
    let o = read op [ "input"; "n" ] arg ~wrong ~unknown:5787901 in
    let n = size (need ~missing:5787906 any o "n") in
    f n (Expr.compile ?vars (need ~missing:5787907 any o "input"))
  in
  let several ?(by_value = 0) ranking fold slide n e =
    let what = if by_value = 0 then ranked_by ranking n [] e else ranked_by ranking n [ (e, by_value) ] e in
    { what; take = run e; make = (fun key -> fold (n.of_key key) ()); slide = (fun () -> slide (n.of_key no_key) ()) }
  in
  let ranked ~many ~last =
    let o = read op (if many then [ "n"; "output"; "sortBy" ] else [ "output"; "sortBy" ]) arg ~wrong:5788001 ~unknown:5788002 in
    if many then ranked ?vars o (size (need ~missing:5788003 any o "n")) ~last else alone (ranked ?vars o one ~last)
  in
  match op with
  | "$sum" -> values (fun e -> Sum e) Fold.sum Slide.sum
  | "$avg" -> values (fun e -> Average e) Fold.average Slide.average
  | "$min" -> values (fun e -> Min e) (Fold.min ?collation) (Slide.min ?collation)
  | "$max" -> values (fun e -> Max e) (Fold.max ?collation) (Slide.max ?collation)
  | "$stdDevPop" -> values (fun e -> Deviation_of_all e) (Fold.deviation ~sample:false) (Slide.deviation ~sample:false)
  | "$stdDevSamp" -> values (fun e -> Deviation_of_some e) (Fold.deviation ~sample:true) (Slide.deviation ~sample:true)
  | "$first" -> let e = Expr.compile ?vars arg in { (alone (first one e)) with what = First e }
  | "$last" -> let e = Expr.compile ?vars arg in { (alone (several Last_ones Fold.last_n last one e)) with what = Last e; make = (fun _ -> Fold.last ()) }
  | "$push" -> values (fun e -> Push e) Fold.push Slide.push
  | "$addToSet" -> values (fun e -> Add_to_set e) (Fold.add_to_set ?collation) (Slide.add_to_set ?collation)
  | "$concatArrays" -> value Fold.concat Slide.concat
  | "$setUnion" -> value (Fold.union ?collation) (Slide.union ?collation)
  | "$mergeObjects" -> value Fold.merge (fun () -> refuse 5461500 "$mergeObjects is not supported with a removable window")
  | "$count" ->
    if arg <> Document [] then refuse (if window then 9 else 14) "$count takes no arguments, i.e. $count:{}";
    { what = Sum (Expr.compile (Int 1)); take = Fun.id; make = (fun _ -> Fold.count ()); slide = Slide.count }
  | "$firstN" -> input ~wrong:5787801 first
  | "$lastN" -> input ~wrong:5787801 (several Last_ones Fold.last_n last)
  | "$minN" -> input ~wrong:5787900 (several ~by_value:1 Least_ones (Fold.min_n ?collation) (Slide.min_n ?collation))
  | "$maxN" -> input ~wrong:5787900 (several ~by_value:1 Greatest_ones (Fold.max_n ?collation) (Slide.max_n ?collation))
  | "$top" -> ranked ~many:false ~last:false
  | "$topN" -> ranked ~many:true ~last:false
  | "$bottom" -> ranked ~many:false ~last:true
  | "$bottomN" -> ranked ~many:true ~last:true
  | "$median" | "$percentile" -> percentiles ?vars op arg
  | ("$accumulator" | "$_internalJsReduce") when not window ->
    let take, make = (if op = "$accumulator" then Custom.accumulator else Custom.reducing) ?vars arg in
    { what = Other; take; make; slide = Slide.count }
  | _ -> if window then refuse 9 "Unrecognized window function, %s" op else refuse 15952 "unknown group operator '%s'" op

let of_group ?vars (name, (spec : Bson.t)) =
  match spec with
  | Document ((op, arg) :: others) when Bson.is_operator_key op -> (
    if String.contains name '.' then refuse 40235 "The field name '%s' cannot contain '.'" name;
    if Bson.is_operator_key name then refuse 40236 "The field name '%s' cannot be an operator name" name;
    if others <> [] then refuse 40238 "The field '%s' must specify one accumulator" name;
    match arg with Array _ -> refuse 40237 "The %s accumulator is a unary operator" op | _ -> compile ?vars op arg)
  | _ -> refuse 40234 "The field '%s' must be an accumulator object" name
