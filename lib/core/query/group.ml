open Refused
open Options
module Table = Fold.Table

let collation vars = Option.bind vars (fun (v : Vars.t) -> v.collation)

type outputs = (string * Accumulator.t) array
type group = { key : Bson.t; folds : Fold.t array }

let outputs ?vars fields : outputs = Array.of_list (List.map (fun ((name, _) as field) -> (name, Accumulator.of_group ?vars field)) fields)
let start (outputs : outputs) key = { key; folds = Array.map (fun (_, (a : Accumulator.t)) -> a.make key) outputs }

let add (outputs : outputs) { folds; _ } doc =
  for i = 0 to Array.length outputs - 1 do
    folds.(i).add ((snd outputs.(i)).take doc);
    Pace.at i
  done

let finish (outputs : outputs) { key; folds } : Bson.t =
  Document (("_id", key) :: Array.to_list (Array.map2 (fun (name, _) (f : Fold.t) -> (name, f.result ())) outputs folds))

let by ?collation key outputs : Flow.stage =
  Flow.gather (fun () ->
      let groups = Table.create 64 and all = ref [] and last = ref None in
      let found key =
        let seen = Collation.value collation key in
        match Table.find_opt groups seen with
        | Some _ as found -> found
        | None ->
          let g = start outputs key in
          Table.add groups seen g;
          all := g :: !all;
          Some g
      in
      let add doc =
        let key = key doc in
        (* a constant is the same value each time *)
        (match !last with Some g when g.key == key -> () | _ -> last := found key);
        add outputs (Option.get !last) doc
      in
      { add; result = (fun () -> Seq.map (finish outputs) (List.to_seq (List.rev !all))) })

(* A field alone is null where it is missing. Of several, what is missing is left out, and that is another key than null. *)
let key ?vars (id : Bson.t) =
  let is_constant = function _, (Bson.Int _ | Int64 _ | Float _ | Decimal128 _ | Bool _) -> true | _ -> false in
  let empty : Bson.t =
    match id with
    | Document ((name, _) :: others as fields) when not (Bson.is_operator_key name) ->
      if List.exists is_constant fields then refuse 17390 "$group does not support inclusion-style expressions";
      Document (if List.is_empty others then [ (name, Null) ] else [])
    | _ -> Document []
  in
  let e = Expr.compile ?vars id in
  (e, fun doc -> match Expr.run e doc with Document [] -> empty | v -> Fold.or_null v)

type t = { spec : Bson.t; id : Expr.t; key : Bson.t -> Bson.t; outputs : outputs; collation : Collation.t option }

let compile ?vars (spec : Bson.t) =
  let fields = match spec with Document fields -> fields | _ -> refuse 15947 "a group's fields must be specified in an object" in
  (* in the order in which they stand, so that of several mistakes the first is found *)
  let id = ref None in
  let output (name, e) =
    if name <> "_id" then Some (name, Accumulator.of_group ?vars (name, e))
    else if Option.is_some !id then refuse 15948 "a group's _id may only be specified once"
    else (id := Some (key ?vars e); None)
  in
  let outputs = Array.of_list (List.filter_map output fields) in
  match !id with Some (id, key) -> { spec; id; key; outputs; collation = collation vars } | None -> refuse 15955 "a group specification must include an _id"

let flow t = by ?collation:t.collation t.key t.outputs

(* ---- $bucket ------------------------------------------------------------------------------ *)

let is_computed : Bson.t -> bool = function
  | String s -> String.length s > 1 && s.[0] = '$'
  | Document ((op, _) :: _) -> Bson.is_operator_key op
  | _ -> false

let one_each = ("count", Bson.doc [ ("$sum", Int 1) ])

let by_count (by : Bson.t) =
  if not (is_computed by) then
    refuse (match by with String _ -> 40148 | Document _ -> 40147 | _ -> 40149) "the sortByCount field must be defined as a $-prefixed path or an expression";
  Bson.doc [ ("_id", by); one_each ]

let or_count = function
  | None -> [ one_each ]
  | Some fields ->
    if Bson.get fields "_id" <> None then refuse 15948 "a group's _id may only be specified once";
    Bson.fields fields

let ascending collation bounds =
  let check i bound =
    if i > 0 then begin
      let before = bounds.(i - 1) in
      if Bson.type_rank before <> Bson.type_rank bound then refuse 40193 "All values in the 'boundaries' option to $bucket must have the same type";
      if Collation.compare collation before bound >= 0 then
        refuse 40194 "The 'boundaries' option to $bucket must be sorted, but elements %d and %d are not in ascending order (%s is not less than %s)." (i - 1) i
          (Bson.to_string before) (Bson.to_string bound)
    end
  in
  Array.iteri check bounds

let bucket ?vars ~without spec =
  let o = read "$bucket" [ "groupBy"; "boundaries"; "default"; "output" ] spec ~wrong:40201 ~unknown:40197 in
  let by_ = need ~missing:40198 any o "groupBy" in
  if not (is_computed by_ || by_ = String "$") then refuse 40202 "The $bucket 'groupBy' field must be defined as a $-prefixed path or an expression";
  let bounds = Array.of_list (List.map (constant ?vars 40191) (need ~missing:40198 (list ~wrong:40200) o "boundaries")) in
  let last = Array.length bounds - 1 in
  if last < 1 then refuse 40192 "The $bucket 'boundaries' field must have at least 2 values";
  let collation = collation vars in
  ascending collation bounds;
  let seen = Collation.value collation in
  let edges = Array.map seen bounds in
  let within v = Bson.compare v edges.(0) >= 0 && Bson.compare v edges.(last) < 0 in
  let default = Option.map (constant ?vars 40195) (any o "default") in
  if Option.fold ~none:false ~some:(fun v -> within (seen v)) default then
    refuse 40199 "The $bucket 'default' field must be less than the lowest boundary or greater than or equal to the highest boundary";
  let fields = or_count (document ~wrong:40196 o "output") in
  let outputs = outputs ?vars fields in
  let value = Expr.compile ?vars by_ in
  let without = if Option.is_some (Expr.constant value) then 40069 else without in
  let rec below v low high =
    if high - low = 1 then bounds.(low)
    else
      let middle = (low + high) / 2 in
      if Bson.compare v edges.(middle) >= 0 then below v middle high else below v low middle
  in
  let key v =
    let v = seen (Fold.or_null v) in
    if within v then below v 0 last
    else match default with Some key -> key | None -> refuse without "$bucket could not find a matching bucket for an input, and no default was specified"
  in
  let id = Expr.map (fun value -> Between (value, bounds, default)) key value in
  { spec = Document (("_id", by_) :: fields); id; key = Expr.run id; outputs; collation }

let written t =
  let just v = Bson.Document [ ("$const", v) ] in
  let id by : Bson.t =
    match Expr.term t.id with
    | Computed { form = Between (_, bounds, default); _ } ->
      let test op bound = Bson.Document [ (op, Array [ by; just bound ]) ] in
      let within i = Bson.Document [ ("$and", Array [ test "$gte" bounds.(i); test "$lt" bounds.(i + 1) ]) ] in
      let branch i = Bson.Document [ ("case", within i); ("then", just bounds.(i)) ] in
      let default = Option.to_list (Option.map (fun v -> ("default", just v)) default) in
      Document [ ("$switch", Document (("branches", Array (List.init (Array.length bounds - 1) branch)) :: default)) ]
    | _ -> by
  in
  Bson.Document (List.map (function "_id", by -> ("_id", id by) | output -> output) (Bson.fields t.spec))

(* ---- $bucketAuto ---------------------------------------------------------------------------- *)

(* a document, what it is grouped by, as it is and as the collation has it, and when it came *)
type placed = { value : Bson.t; seen : Bson.t; turn : int; doc : Bson.t }

type bucket = { from : int; upto : int; bounds : Bson.t }

(* A bucket takes its share of the documents, which are sorted, and those that would lie below its upper bound. *)
let[@tail_mod_cons] rec shared round placed ~share ~buckets ?lower from =
  let n = Array.length placed in
  if from = n then []
  else begin
    let upto = if buckets = 1 then n else Int.min n (from + share) in
    let { value; seen; _ } = placed.(upto - 1) in
    let bound = match round with None -> seen | Some round -> round `Up value in
    (* there is no next number above zero, which is its own bound *)
    let is_zero = Bson.as_float bound = Some 0. in
    let belongs p = let c = Bson.compare p.seen bound in c < 0 || (c = 0 && (round = None || is_zero)) in
    let rec extend i = if i < n && belongs placed.(i) then extend (i + 1) else i in
    let upto = extend upto in
    let upper =
      match round with
      | None -> placed.(Int.min upto (n - 1)).value
      | Some round when upto < n && is_zero -> round `Down placed.(upto).value
      | _ -> bound
    in
    let lower = match (lower, round) with Some lower, _ -> lower | None, None -> placed.(from).value | None, Some round -> round `Down placed.(from).value in
    { from; upto; bounds = Document [ ("min", lower); ("max", upper) ] } :: shared round placed ~share ~buckets:(buckets - 1) ~lower:upper upto
  end

(* These see the documents of a bucket in the order in which they came, and the others in that of their values. *)
let in_turn (_, (spec : Bson.t)) =
  match spec with
  | Document [ (("$push" | "$first" | "$last" | "$firstN" | "$lastN" | "$concatArrays" | "$mergeObjects"), _) ] -> true
  | _ -> false

let bucket_auto ?vars spec : Flow.stage =
  let o = read "$bucketAuto" [ "groupBy"; "buckets"; "output"; "granularity" ] spec ~wrong:40240 ~unknown:40245 in
  let by_ = need ~missing:40246 any o "groupBy" in
  if not (is_computed by_) then refuse 40239 "The $bucketAuto 'groupBy' field must be defined as a $-prefixed path or an expression";
  let value = Expr.compile ?vars by_ in
  let buckets = need ~missing:40246 (number ~wrong:40241) o "buckets" in
  let output = document ~wrong:40244 o "output" in
  let fields = or_count (if output = Some (Document []) then None else output) in
  let outputs = outputs ?vars fields and in_turn = Array.of_list (List.map in_turn fields) in
  let round = Option.map Granularity.find (string ~wrong:40261 o "granularity") and collation = collation vars in
  let buckets =
    match Num.to_int64 buckets with
    | Some n when Int64.compare n 0L > 0 && Int64.compare n 2147483647L <= 0 -> Int64.to_int n
    | Some n when Int64.compare n 0L <= 0 && Int64.compare n (-2147483648L) >= 0 -> refuse 40243 "The $bucketAuto 'buckets' field must be greater than 0, but found: %Ld" n
    | _ -> refuse 40242 "The $bucketAuto 'buckets' field must be representable as a 32-bit integer"
  in
  Flow.gather (fun () ->
      let placed = ref [] and n = ref 0 in
      let result () =
        let placed = Array.of_list (Best.sort ~prefix:(fun p -> Bson.prefix p.seen) (fun a b -> Bson.compare a.seen b.seen) (List.rev !placed)) in
        let bucket { from; upto; bounds } =
          let by_value = Array.to_list (Array.sub placed from (upto - from)) in
          let by_turn = lazy (List.sort (fun a b -> Int.compare a.turn b.turn) by_value) in
          let g = start outputs bounds in
          let tell i (_, (a : Accumulator.t)) = List.iter (fun p -> g.folds.(i).add (a.take p.doc)) (if in_turn.(i) then Lazy.force by_turn else by_value) in
          Array.iteri tell outputs;
          finish outputs g
        in
        let share = Int.max 1 (int_of_float (Float.round (float_of_int !n /. float_of_int buckets))) in
        Seq.map bucket (List.to_seq (shared round placed ~share ~buckets 0))
      in
      let add doc =
        let value = Fold.or_null (Expr.run value doc) in
        if round <> None then Granularity.check value;
        incr n;
        placed := { value; seen = Collation.value collation value; turn = !n; doc } :: !placed
      in
      { add; result })
