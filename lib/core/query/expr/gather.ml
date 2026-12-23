open Refused
open Term

let result fold each =
  let f : Fold.t = fold () in
  each f.add;
  f.result ()

(* the accumulators, over the arguments or over the array that a single one is *)
let over fold c =
  let terms = all c in
  combine c terms (fun env ->
      result fold (fun add ->
          match terms with
          | [ t ] -> ( match value env t with Array l -> List.iter add l | v -> add v)
          | _ -> List.iter (fun t -> add (value env t)) terms))

let some_n ~not_object fold c =
  let parts = named (late c) ~not_object ~unknown:5787901 [ "input"; "n" ] in
  let n = need c 5787906 "n" parts and input = need c 5787907 "input" parts in
  let size env =
    let v = value env n in
    let wrong code = needs code c.op "a positive whole number as 'n'" v in
    if not (Num.is_number v) then wrong 5787902;
    let long = as_long v in
    if Int64.to_float long <> Num.to_float v then wrong 5787903;
    if long <= 0L then wrong 5787908;
    Int64.to_int (min long 0x3fffffffL)
  in
  Computed
    (fun env ->
      let n = size env in
      let l = elements 5788200 c.op (value env input) in
      result (fold n) (fun add -> List.iter add l))

let shares = "numbers from 0 to 1 as 'p'"

let share op v =
  match Bson.as_float v with Some f when f >= 0. && f <= 1. -> f | found -> needs (if found = None then 7750302 else 7750303) op shares v

let percentiles c =
  let median = c.op = "$median" in
  let parts = unread c ~not_object:(if median then 7436201 else 7436200) ~unknown:40415 (if median then [ "input"; "method" ] else [ "input"; "p"; "method" ]) in
  let need which = need c 40414 which parts in
  let input = build (late c) (need "input") in
  let way = match need "method" with String s -> s | v -> needs (if v = Null then 40414 else 14) c.op "a string as 'method'" v in
  let ps, make =
    if median then ([ 0.5 ], List.hd)
    else
      match build c (need "p") with
      | Constant (Array (_ :: _ as l)) -> (List.map (share c.op) l, fun l -> Bson.Array l)
      | Constant v -> needs 7750301 c.op shares v
      | Computed _ -> refuse 7750300 "%s needs constants as 'p'" c.op
  in
  if way <> "approximate" then refuse 2 "%s knows no method '%s'" c.op way;
  Computed (fun env -> result (Fold.percentiles ps make) (fun add -> match value env input with Array l -> List.iter add l | v -> add v))

let find : string -> (call -> t) option = function
  | "$sum" -> Some (over Fold.sum)
  | "$avg" -> Some (over Fold.average)
  | "$min" -> Some (over Fold.min)
  | "$max" -> Some (over Fold.max)
  | "$stdDevPop" -> Some (over (Fold.deviation ~sample:false))
  | "$stdDevSamp" -> Some (over (Fold.deviation ~sample:true))
  | "$mergeObjects" -> Some (over Fold.merge)
  | "$firstN" -> Some (some_n ~not_object:5787801 Fold.first_n)
  | "$lastN" -> Some (some_n ~not_object:5787801 Fold.last_n)
  | "$minN" -> Some (some_n ~not_object:5787900 Fold.min_n)
  | "$maxN" -> Some (some_n ~not_object:5787900 Fold.max_n)
  | "$median" | "$percentile" -> Some percentiles
  | _ -> None
