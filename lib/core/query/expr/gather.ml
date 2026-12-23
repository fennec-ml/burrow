open Refused
open Term

let result fold each =
  let f : Fold.t = fold () in
  each f.add;
  f.result ()

(* the accumulators, over the arguments or over the array that a single one is *)
let over ?(order = As_written) fold c =
  match arguments c with
  | [ _ ] -> map c (fun v -> result fold (fun add -> match v with Bson.Array l -> List.iter add l | v -> add v)) (one c)
  | _ -> nary order (fun _ env terms -> result fold (fun add -> List.iter (fun t -> add (value env t)) terms)) c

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
  match Bson.as_float v with Some f when Fold.is_share f -> f | found -> needs (if found = None then 7750302 else 7750303) op shares v

let percentiles c =
  let median = c.op = "$median" in
  let names = if median then [ "input"; "method" ] else [ "input"; "p"; "method" ] in
  let read name (e : Bson.t) =
    match e with String _ | Null -> e | _ -> if name = "method" then needs 14 c.op "a string as 'method'" e else e
  in
  let parts = named_by read c ~not_object:(if median then 7436201 else 7436200) ~unknown:40415 names in
  if List.compare_lengths parts (Bson.fields c.arg) < 0 then refuse 40413 "%s has something twice" c.op;
  let input, p, way =
    match (part "input" parts, (if median then Some (Bson.Array [ Float 0.5 ]) else part "p" parts), part "method" parts) with
    | Some input, Some p, Some (String way) -> (input, p, way)
    | _ -> refuse 40414 "%s needs %s" c.op (String.concat ", " names)
  in
  let input = build (late c) input in
  let p = apart c (build (at_once c)) p in
  Option.iter raise p.failed;
  let ps =
    match p.term with
    | Constant (Array (_ :: _ as l)) -> List.map (share c.op) l
    | Constant v -> needs 7750301 c.op shares v
    | Computed _ -> refuse 7750300 "%s needs constants as 'p'" c.op
  in
  if way <> "approximate" then refuse 2 "%s knows no method '%s'" c.op way;
  let make = if median then List.hd else fun l -> Bson.Array l in
  Computed
    (fun env ->
      match value env input with
      | Array l -> result (Fold.percentiles ps make) (fun add -> List.iter add l)
      (* a single number is each of them, and NaN, too *)
      | v -> let v = match Bson.as_float v with Some f -> Bson.Float f | None -> Null in make (List.map (fun _ -> v) ps))

let find : string -> (call -> t) option = function
  | "$sum" -> Some (over ~order:In_any_order Fold.sum)
  | "$avg" -> Some (over Fold.average)
  | "$min" -> Some (fun c -> over ~order:In_any_order (Fold.min ?collation:(collation c)) c)
  | "$max" -> Some (fun c -> over ~order:In_any_order (Fold.max ?collation:(collation c)) c)
  | "$stdDevPop" -> Some (over (Fold.deviation ~sample:false))
  | "$stdDevSamp" -> Some (over (Fold.deviation ~sample:true))
  | "$mergeObjects" -> Some (over Fold.merge)
  | "$firstN" -> Some (some_n ~not_object:5787801 Fold.first_n)
  | "$lastN" -> Some (some_n ~not_object:5787801 Fold.last_n)
  | "$minN" -> Some (fun c -> some_n ~not_object:5787900 (Fold.min_n ?collation:(collation c)) c)
  | "$maxN" -> Some (fun c -> some_n ~not_object:5787900 (Fold.max_n ?collation:(collation c)) c)
  | "$median" | "$percentile" -> Some percentiles
  | _ -> None
