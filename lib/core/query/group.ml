open Refused
open Options
module Table = Fold.Table

type outputs = (string * Accumulator.t) array
type group = { key : Bson.t; folds : Fold.t array }

let outputs ?vars fields : outputs = Array.of_list (List.map (fun ((name, _) as field) -> (name, Accumulator.of_group ?vars field)) fields)
let start (outputs : outputs) key = { key; folds = Array.map (fun (_, (a : Accumulator.t)) -> a.make key) outputs }

let add (outputs : outputs) { folds; _ } doc =
  for i = 0 to Array.length outputs - 1 do
    folds.(i).add ((snd outputs.(i)).take doc)
  done

let finish (outputs : outputs) { key; folds } : Bson.t =
  Document (("_id", key) :: Array.to_list (Array.map2 (fun (name, _) (f : Fold.t) -> (name, f.result ())) outputs folds))

let by ?(sorted = false) key outputs : Flow.stage =
  Flow.gather (fun () ->
      let groups = Table.create 64 and all = ref [] in
      let add doc =
        let key = key doc in
        let g =
          match Table.find_opt groups key with
          | Some g -> g
          | None ->
            let g = start outputs key in
            Table.add groups key g;
            all := g :: !all;
            g
        in
        add outputs g doc
      in
      let result () =
        let all = if sorted then List.sort (fun a b -> Bson.compare a.key b.key) !all else List.rev !all in
        Seq.map (finish outputs) (List.to_seq all)
      in
      { add; result })

(* A field alone is null where it is missing. Of several, what is missing is left out, and that is another key than null. *)
let key ?vars (id : Bson.t) =
  let id : Bson.t =
    match id with
    | Document ((name, e) :: rest as fields) when not (Bson.is_operator_key name) ->
      if List.exists (function _, (Bson.Int _ | Int64 _ | Float _ | Decimal128 _ | Bool _) -> true | _ -> false) fields then
        refuse 17390 "$group does not support inclusion-style expressions";
      if List.is_empty rest then Document [ (name, Document [ ("$ifNull", Array [ e; Null ]) ]) ] else id
    | _ -> id
  in
  let e = Expr.compile ?vars id in
  fun doc -> Fold.or_null (Expr.run e doc)

let group ?vars (spec : Bson.t) =
  let fields = match spec with Document fields -> fields | _ -> refuse 15947 "a group's fields must be specified in an object" in
  let ids, fields = List.partition (fun (name, _) -> name = "_id") fields in
  let outputs = outputs ?vars fields in
  match ids with
  | [ (_, id) ] -> by (key ?vars id) outputs
  | [] -> refuse 15955 "a group specification must include an _id"
  | _ -> refuse 15948 "a group's _id may only be specified once"

(* ---- $bucket ------------------------------------------------------------------------------ *)

let is_computed : Bson.t -> bool = function
  | String s -> Bson.is_operator_key s
  | Document ((op, _) :: _) -> Bson.is_operator_key op
  | _ -> false

let one_each = ("count", Bson.doc [ ("$sum", Int 1) ])

let by_count (by : Bson.t) =
  if not (is_computed by) then
    refuse (match by with String _ -> 40148 | Document _ -> 40147 | _ -> 40149) "the sortByCount field must be defined as a $-prefixed path or an expression";
  Bson.doc [ ("_id", by); one_each ]

let or_count ?vars = function
  | None -> outputs [ one_each ]
  | Some fields ->
    if Bson.get fields "_id" <> None then refuse 15948 "a group's _id may only be specified once";
    outputs ?vars (Bson.fields fields)

let ascending bounds =
  let check i bound =
    if i > 0 then begin
      let before = bounds.(i - 1) in
      if Bson.type_rank before <> Bson.type_rank bound then refuse 40193 "All values in the 'boundaries' option to $bucket must have the same type";
      if Bson.compare before bound >= 0 then refuse 40194 "The 'boundaries' option to $bucket must be sorted, but %s comes first" (Bson.to_string before)
    end
  in
  Array.iteri check bounds

let bucket ?vars spec =
  let o = read "$bucket" [ "groupBy"; "boundaries"; "default"; "output" ] spec ~wrong:40201 ~unknown:40197 in
  let by_ = need ~missing:40198 any o "groupBy" in
  if not (is_computed by_) then refuse 40202 "The $bucket 'groupBy' field must be defined as a $-prefixed path or an expression";
  let bounds = Array.of_list (List.map (constant ?vars 40191) (need ~missing:40198 (list ~wrong:40200) o "boundaries")) in
  let last = Array.length bounds - 1 in
  if last < 1 then refuse 40192 "The $bucket 'boundaries' field must have at least 2 values";
  ascending bounds;
  let within v = Bson.compare v bounds.(0) >= 0 && Bson.compare v bounds.(last) < 0 in
  let default = Option.map (constant ?vars 40195) (any o "default") in
  if Option.fold ~none:false ~some:within default then refuse 40199 "The $bucket 'default' field must be less than the lowest boundary or greater than or equal to the highest boundary";
  let outputs = or_count ?vars (document ~wrong:40196 o "output") and value = Expr.compile ?vars by_ in
  let rec below v low high =
    if high - low = 1 then bounds.(low)
    else
      let middle = (low + high) / 2 in
      if Bson.compare v bounds.(middle) >= 0 then below v middle high else below v low middle
  in
  let key doc =
    let v = Fold.or_null (Expr.run value doc) in
    if within v then below v 0 last
    else match default with Some key -> key | None -> refuse 7158303 "$bucket could not find a matching bucket for an input, and no default was specified"
  in
  by ~sorted:true key outputs

(* ---- $bucketAuto ---------------------------------------------------------------------------- *)

(* [sorted] are the documents with their values. A bucket takes its share of them, and those that would lie below its upper bound. *)
let rec shared outputs round sorted ~share ~buckets ?lower from () =
  let n = Array.length sorted in
  if from = n then Seq.Nil
  else begin
    let value i = fst sorted.(i) in
    let upto = if buckets = 1 then n else Int.min n (from + share) in
    let bound = match round with None -> value (upto - 1) | Some round -> round `Up (value (upto - 1)) in
    let belongs v = let c = Bson.compare v bound in c < 0 || (c = 0 && round = None) in
    let rec extend i = if i < n && belongs (value i) then extend (i + 1) else i in
    let upto = extend upto in
    let upper =
      match round with
      | None when upto < n -> value upto
      (* zero has no number above it that is the next one *)
      | Some round when upto < n && Bson.as_float bound = Some 0. -> round `Down (value upto)
      | _ -> bound
    in
    let lower = match (lower, round) with Some lower, _ -> lower | None, None -> value from | None, Some round -> round `Down (value from) in
    let g = start outputs (Document [ ("min", lower); ("max", upper) ]) in
    for i = from to upto - 1 do add outputs g (snd sorted.(i)) done;
    Seq.Cons (finish outputs g, shared outputs round sorted ~share ~buckets:(buckets - 1) ~lower:upper upto)
  end

let bucket_auto ?vars spec : Flow.stage =
  let o = read "$bucketAuto" [ "groupBy"; "buckets"; "output"; "granularity" ] spec ~wrong:40240 ~unknown:40245 in
  let by_ = need ~missing:40246 any o "groupBy" in
  if not (is_computed by_) then refuse 40239 "The $bucketAuto 'groupBy' field must be defined as a $-prefixed path or an expression";
  let buckets =
    match Num.to_int64 (need ~missing:40246 (number ~wrong:40241) o "buckets") with
    | Some n when Int64.compare n 0L > 0 && Int64.compare n 2147483647L <= 0 -> Int64.to_int n
    | Some n when Int64.compare n 0L <= 0 && Int64.compare n (-2147483648L) >= 0 -> refuse 40243 "The $bucketAuto 'buckets' field must be greater than 0, but found: %Ld" n
    | _ -> refuse 40242 "The $bucketAuto 'buckets' field must be representable as a 32-bit integer"
  in
  let output = document ~wrong:40244 o "output" in
  let outputs = or_count ?vars (if output = Some (Document []) then None else output) and value = Expr.compile ?vars by_ in
  let round = Option.map Granularity.find (string ~wrong:40261 o "granularity") in
  Flow.gather (fun () ->
      let docs = ref [] in
      let result () =
        let sorted = Array.of_list (List.stable_sort (fun (a, _) (b, _) -> Bson.compare a b) (List.rev !docs)) in
        let share = Int.max 1 (int_of_float (Float.round (float_of_int (Array.length sorted) /. float_of_int buckets))) in
        shared outputs round sorted ~share ~buckets 0
      in
      { add = (fun doc -> docs := (Fold.or_null (Expr.run value doc), doc) :: !docs); result })
