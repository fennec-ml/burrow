type range = Point of string | Between of string * string option
type t = range list

(* ---- ranges --------------------------------------------------------------------------------------

   No encoding begins another one, so a range from one of them to the successor of the same has nothing else in it. *)

let successor = Key_codec.successor
let lo = function Point e | Between (e, _) -> e
let hi = function Point e -> successor e | Between (_, hi) -> hi
let below s = function None -> true | Some hi -> String.compare s hi < 0
let least a b = match (a, b) with Some x, Some y -> if String.compare x y <= 0 then a else b | None, x | x, None -> x
let greatest a b = match (a, b) with Some x, Some y -> if String.compare x y >= 0 then a else b | _ -> None
let everything = [ Between ("", None) ]

let by_lo a b = String.compare (lo a) (lo b)
let rec is_sorted = function a :: (b :: _ as rest) -> by_lo a b <= 0 && is_sorted rest | _ -> true

let union ranges =
  let[@tail_mod_cons] rec join = function
    | (Point e as a) :: (Point f :: _ as rest) when not (String.equal e f) -> a :: join rest
    | a :: b :: rest when below (lo b) (hi a) -> join ((if a = b then a else Between (lo a, greatest (hi a) (hi b))) :: rest)
    | a :: rest -> a :: join rest
    | [] -> []
  in
  (* the values of a list are in their order already *)
  join (if is_sorted ranges then ranges else List.sort by_lo ranges)

let intersect a b =
  let meet x y =
    match (x, y) with
    | Point e, r | r, Point e -> if String.compare (lo r) e <= 0 && below e (hi r) then Some (Point e) else None
    | Between (a, b), Between (c, d) ->
      let lo = max a c and hi = least b d in
      if below lo hi then Some (Between (lo, hi)) else None
  in
  List.concat_map (fun x -> List.filter_map (meet x) b) a

let complement ranges =
  let[@tail_mod_cons] rec go from = function
    | [] -> [ Between (from, None) ]
    | r :: rest -> (
      let is_gap = String.compare from (lo r) < 0 in
      match hi r with
      | Some hi -> if is_gap then Between (from, Some (lo r)) :: go hi rest else go hi rest
      | None -> if is_gap then [ Between (from, Some (lo r)) ] else [])
  in
  go "" ranges

let turned ranges =
  let turn = function
    | Point e -> Point (Key_codec.complement e)
    | Between (lo, hi) ->
      let behind s = successor (Key_codec.complement s) in
      Between ((match hi with None -> "" | Some hi -> Option.value ~default:"" (behind hi)), behind lo)
  in
  List.rev_map turn ranges

let points ranges = List.for_all (function Point _ -> true | Between _ -> false) ranges
let includes ranges v = let e = Key_codec.encode v in List.exists (fun r -> String.compare (lo r) e <= 0 && below e (hi r)) ranges
let is_within a b = union (intersect a b) = a

(* ---- conditions ----------------------------------------------------------------------------------- *)

let value v = Point (Key_codec.encode v)
let rank = Bson.type_rank
let of_rank rank = let first, behind = Key_codec.bracket rank in Between (first, Some behind)
let texts = of_rank (rank (String ""))
let has_text ranges = intersect ranges (union [ texts; of_rank (rank (Document [])); of_rank (rank (Array [])) ]) <> []

(* NaN is the first of them, and in no range *)
let numbers = match of_rank (rank (Int 0)) with Between (_, hi) -> Between (Option.get (successor Key_codec.nan), hi) | r -> r

let compared ~arrays (v : Bson.t) ~below ~with_it =
  let e = Key_codec.encode v in
  match v with
  | Array _ | Min_key | Max_key -> None
  | Null -> Some ((if with_it then [ Point e ] else []), not arrays)
  | _ when e = Key_codec.nan -> Some ((if with_it then [ Point e ] else []), true)
  | _ ->
    let all = if rank v = rank (Int 0) then numbers else of_rank (rank v) in
    let half = match (below, with_it) with
      | true, true -> Between ("", successor e)
      | true, false -> Between ("", Some e)
      | false, true -> Between (e, None)
      | false, false -> Between (Option.get (successor e), None)
    in
    Some (intersect [ all ] [ half ], true)

(* What an expression has there if no array is on the way: one value, or nothing. That comes before null, but not in an index. *)
let beyond (bound : Bson.t) ~below ~equal =
  let e = Key_codec.encode bound and unsure = bound = Null && below <> equal in
  let ranges =
    match (below, equal || unsure) with
    | true, true -> [ Between ("", successor e) ]
    | true, false -> [ Between ("", Some e) ]
    | false, true -> [ Between (e, None) ]
    | false, false -> Option.fold ~none:[] ~some:(fun next -> [ Between (next, None) ]) (successor e)
  in
  Some (ranges, not unsure)

(* by the number of the type, and whether no other has the same place in the order *)
let of_type code =
  match code with
  | -1 -> Some (value Min_key, true)
  | 1 | 16 | 18 | 19 -> Some (of_rank (rank (Int 0)), false)
  | 2 | 14 -> Some (texts, false)
  | 3 -> Some (of_rank (rank (Document [])), true)
  | 5 -> Some (of_rank (rank (Binary { subtype = 0; data = "" })), true)
  | 7 -> Some (of_rank (rank (Object_id "")), true)
  | 8 -> Some (of_rank (rank (Bool true)), true)
  | 9 -> Some (of_rank (rank (Date 0L)), true)
  | 10 -> Some (value Null, false)
  | 11 -> Some (of_rank (rank (Regex { pattern = ""; options = "" })), true)
  | 13 -> Some (of_rank (rank (Code "")), true)
  | 17 -> Some (of_rank (rank (Timestamp { t = 0; i = 0 })), true)
  | 127 -> Some (value Max_key, true)
  | _ -> None

let rec of_condition ?collation ~arrays c = Option.bind (Selector.of_entries collation c) (of_keys ?collation ~arrays)

and of_keys ?collation ~arrays (c : Selector.condition) =
  let compared = compared ~arrays in
  match c with
  | Eq Null -> Some ([ value Null ], not arrays)
  (* it can be an element, too, and if it is the value itself then its first element has an entry *)
  | Eq (Array l as v) -> Some (union [ value v; value (match l with [] -> Path.empty | first :: _ -> first) ], false)
  | Eq v -> Some ([ value v ], true)
  | Lt v -> compared v ~below:true ~with_it:false
  | Lte v -> compared v ~below:true ~with_it:true
  | Gt v -> compared v ~below:false ~with_it:false
  | Gte v -> compared v ~below:false ~with_it:true
  | In (values, patterns) ->
    any (List.map (of_keys ~arrays) (List.map (fun v -> Selector.Eq v) (Array.to_list values) @ List.map (fun p -> Selector.Regex p) patterns))
  | Regex p ->
    let pattern, options = Pattern.source p in
    let itself = value (Regex { pattern; options }) in
    Some
      (match Pattern.prefix p with
       | None -> ([ texts; itself ], false)
       | Some (prefix, all) ->
         let e = Key_codec.beginning prefix in
         ([ Between (e, successor e); itself ], all))
  | Type codes -> any (List.map (fun code -> Option.map (fun (range, alone) -> ([ range ], alone)) (of_type code)) codes)
  | Mod _ -> Some ([ numbers ], false)
  | Bits _ -> Some ([ numbers; of_rank (rank (Binary { subtype = 0; data = "" })) ], false)
  | Never -> Some ([], true)
  | Not [ Exists ] -> Some ([ value Null ], false)
  (* every document has some value in the index, so one that does not match has one out of the ranges *)
  | Not l ->
    let opposite c = match of_condition ?collation ~arrays c with Some (ranges, true) -> Some (complement ranges, not arrays) | _ -> None in
    any (List.map opposite l)
  | Beyond { bound; below; equal } when not arrays -> beyond bound ~below ~equal
  | Exists | Size _ | Place _ | Near _ | Element _ | Collated _ | Beyond _ -> None

and any l =
  if List.for_all Option.is_some l then
    let l = List.map Option.get l in
    Some (union (List.concat_map fst l), List.for_all snd l)
  else None
