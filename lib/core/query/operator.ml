open Refused

let missing = Fold.missing

type context = { doc : Bson.t; insert : bool; matched : int option }
type kind = Puts | Takes | Pushes of (int -> bool)
type t = { change : context -> Bson.t -> Bson.t option; kind : kind }

(* longer than every array, and still an Int in JavaScript *)
let endless = 1_000_000_000

let index name =
  let digit n c = (n *. 10.) +. float (Char.code c - 48) in
  if name = "" || String.exists (fun c -> c < '0' || c > '9') name then -1
  else match String.fold_left digit 0. name with n when n > 4294967295. -> -1 | n -> int_of_float (Float.min n (float endless))

let puts change = { change = (fun _ v -> change v); kind = Puts }
let type_name v = if v == missing then "missing" else Schema.type_name v

(* ---- values ------------------------------------------------------------------------- *)

let put v old = if old != missing && Bson.same v old then None else Some v
let keep_if better v old = if old == missing || better (Bson.compare v old) then Some v else None

(* A number stays what it was if the new one is of the same kind and equal to it. NaN equals nothing. *)
let number (v : Bson.t) (old : Bson.t) =
  let equal =
    match (v, old) with
    | Float a, Float b -> a = b
    | Decimal128 a, Decimal128 _ -> a <> "NaN" && Bson.equal v old
    | _ -> Bson.same v old
  in
  if equal then None else Some v

let arithmetic name combine absent by =
  if not (Num.is_number by) then refuse 14 "Cannot %s with non-numeric argument: %s" name (Bson.to_string by);
  fun v ->
    if v == missing then Some absent
    else if not (Num.is_number v) then refuse 14 "Cannot apply %s to a value of non-numeric type %s" name (type_name v)
    else match combine v by with Some w -> number w v | None -> refuse 2 "Failed to apply %s: the result is not a 64-bit integer" name

let bit (operand : Bson.t) =
  let operation (name, (by : Bson.t)) =
    let f =
      match name with
      | "and" -> Int64.logand
      | "or" -> Int64.logor
      | "xor" -> Int64.logxor
      | _ -> refuse 2 "The $bit modifier only supports 'and', 'or', and 'xor', not '%s'" name
    in
    match by with
    | Int _ | Int64 _ -> (f, by)
    | _ -> refuse 2 "The $bit modifier field must be an Integer(32/64 bit); a '%s' is not supported here" (type_name by)
  in
  let operations =
    match operand with
    | Document (_ :: _ as l) -> List.map operation l
    | _ -> refuse 2 "The $bit modifier takes {and: #}, {or: #} or {xor: #}, and no %s" (type_name operand)
  in
  let long : Bson.t -> int64 = function
    | Int n -> Int64.of_int n
    | Int64 n -> n
    | v -> refuse 2 "Cannot apply $bit to a value of non-integral type %s" (type_name v)
  in
  let apply v (f, by) : Bson.t =
    let r = f (long v) (long by) in
    match (v, by) with Bson.Int _, Bson.Int _ -> Int (Int64.to_int r) | _ -> Int64 r
  in
  fun old -> put (List.fold_left apply (if old == missing then Bson.Int 0 else old) operations) old

let current_date now (operand : Bson.t) =
  match operand with
  | Bool _ | Document [ ("$type", String "date") ] -> fun _ -> Some (Bson.Date (match now with Some ms -> ms | None -> !Calendar.now ()))
  | Document [ ("$type", String "timestamp") ] ->
    fun _ -> Some (match now with Some ms -> Timestamp { t = Int64.to_int (Int64.div ms 1000L); i = 1 } | None -> Calendar.timestamp ())
  | _ -> refuse 2 "$currentDate takes true, {$type: 'date'} or {$type: 'timestamp'}, but was given %s" (Bson.to_string operand)

(* ---- arrays ---------------------------------------------------------------------------- *)

let[@tail_mod_cons] rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

(* there are none where nothing is *)
let elements ?(code = 2) name (v : Bson.t) =
  match v with
  | Array l -> l
  | _ when v == missing -> []
  | _ -> refuse code "Cannot apply %s to a value of non-array type %s" name (type_name v)

let rec uses name (selector : Bson.t) =
  match selector with
  | Document l -> List.exists (fun (k, v) -> match k with "$and" | "$or" | "$nor" -> uses name v | _ -> String.equal k name) l
  | Array l -> List.exists (uses name) l
  | _ -> false

let selector spec =
  let ban code name = refuse code "%s is not allowed here: %s" name (Bson.to_string spec) in
  List.iter (fun (name, code) -> if uses name spec then ban code name) [ ("$expr", 224); ("$jsonSchema", 224); ("$text", 2) ];
  let selector = Matcher.compile spec in
  if Matcher.near selector <> None then ban 5626500 "$near";
  selector

let each name code : Bson.t -> Bson.t list = function
  | Array l -> l
  | v -> refuse code "The argument to $each in %s must be an array but it was of type %s" name (type_name v)

(* What a document has at a path, for sorting. An array is taken whole, and one of its elements by a number without zeros. *)
let rec at names (v : Bson.t) =
  let below rest = function Some v -> at rest v | None -> Bson.Null in
  match (names, v) with
  | [], _ -> v
  | name :: rest, Document d -> below rest (Bson.field name d)
  | name :: rest, Array l when index name >= 0 && string_of_int (index name) = name -> below rest (List.nth_opt l (index name))
  | _ -> Null

let sorting (order : Bson.t) =
  let direction v =
    match Bson.as_float v with Some 1. -> Fun.id | Some -1. -> Int.neg | _ -> refuse 2 "The $sort element value must be either 1 or -1"
  in
  match order with
  | Document [] -> refuse 2 "The $sort pattern is empty when it should be a set of fields."
  | Document fields ->
    let field (path, v) =
      let names = String.split_on_char '.' path in
      if List.mem "" names then refuse 2 "The $sort field '%s' has an empty part" path;
      (names, direction v)
    in
    let fields = List.map field fields in
    let key (e : Bson.t) = List.map (fun (names, _) -> match e with Document _ -> at names e | _ -> Bson.Null) fields in
    let rec compare fields a b =
      match (fields, a, b) with
      | (_, turn) :: fields, x :: a, y :: b -> ( match Bson.compare x y with 0 -> compare fields a b | c -> turn c)
      | _ -> 0
    in
    fun l -> List.map (fun e -> (key e, e)) l |> List.stable_sort (fun (a, _) (b, _) -> compare fields a b) |> List.map snd
  | v ->
    let turn = direction v in
    List.stable_sort (fun a b -> turn (Bson.compare a b))

let count name v =
  match Num.to_int64 v with
  | Some n -> Int64.to_int (Int64.max (Int64.of_int (-endless)) (Int64.min (Int64.of_int endless) n))
  | None -> refuse 2 "The value for %s must be an integer value but was given %s" name (Bson.to_string v)

(* before the one at this position of [n], which is counted from the end if it is negative *)
let put_in values position n l =
  if position >= n then l @ values
  else
    let position = if position < 0 then max 0 (n + position) else position in
    take position l @ values @ drop position l

let push (operand : Bson.t) =
  let values, clauses =
    match operand with Document d when List.mem_assoc "$each" d -> (each "$push" 2 (List.assoc "$each" d), d) | v -> ([ v ], [])
  in
  let names = List.map fst clauses in
  let known = [ "$each"; "$position"; "$slice"; "$sort" ] in
  List.iter (fun name -> if not (List.mem name known) then refuse 2 "Unrecognized clause in $push: %s" name) names;
  if List.compare_lengths names (List.sort_uniq String.compare names) <> 0 then
    refuse 2 "Each clause of $push can be there only once: %s" (Bson.to_string operand);
  let clause name read = Option.map read (List.assoc_opt name clauses) in
  let position = clause "$position" (count "$position") and slice = clause "$slice" (count "$slice") and sort = clause "$sort" sorting in
  let more = List.length values in
  let cuts n = match slice with Some most -> n + more > abs most | None -> false in
  let change v =
    let l = elements "$push" v in
    let n = List.length l in
    if more = 0 && (n = 0 || Option.is_none sort) && (not (cuts n)) && v != missing then None
    else
      let l = match position with Some position -> put_in values position n l | None -> l @ values in
      let l = match sort with Some sort -> sort l | None -> l in
      Some (Bson.Array (match slice with Some most when cuts n -> if most < 0 then drop (n + more + most) l else take most l | _ -> l))
  in
  let at_end n = n > 0 && Option.is_none sort && (match position with Some p -> p > n | None -> true) && not (cuts n) in
  { change = (fun _ v -> change v); kind = Pushes at_end }

let add_to_set (operand : Bson.t) =
  let values =
    match operand with
    | Document [ ("$each", v) ] -> each "$addToSet" 14 v
    | Document (("$each", _) :: _) -> refuse 2 "Found unexpected fields after $each in $addToSet: %s" (Bson.to_string operand)
    | v -> [ v ]
  in
  let new_in l =
    if Wide.few values then
      let add added v = if List.exists (Bson.equal v) l || List.exists (Bson.equal v) added then added else v :: added in
      List.rev (List.fold_left add [] values)
    else
      let there = Fold.table l in
      List.filter (fun v -> (not (Fold.Table.mem there v)) && (Fold.Table.add there v (); true)) values
  in
  let change v =
    let l = elements "$addToSet" v in
    match new_in l with [] when v != missing -> None | added -> Some (Bson.Array (l @ added))
  in
  { change = (fun _ v -> change v); kind = Pushes (fun _ -> true) }

let taking ?code name f =
  let change v =
    let l = elements ?code name v in
    let kept = f l in
    if List.compare_lengths l kept = 0 then None else Some (Bson.Array kept)
  in
  { change = (fun _ v -> change v); kind = Takes }

let without name test = taking name (List.filter (fun e -> not (test e)))

(* A condition is asked of a field that holds the element, a selector of an element that is a document. *)
let pull (operand : Bson.t) =
  without "$pull"
    (match operand with
     | _ when Matcher.is_condition operand -> let field = selector (Document [ ("", operand) ]) in fun e -> Matcher.matches field (Document [ ("", e) ])
     | Document _ -> let selector = selector operand in (function Bson.Document _ as e -> Matcher.matches selector e | _ -> false)
     | _ -> Bson.equal operand)

let pull_all : Bson.t -> t = function
  | Array l -> without "$pullAll" (if Wide.few l then fun e -> List.exists (Bson.equal e) l else Fold.Table.mem (Fold.table l))
  | v -> refuse 2 "$pullAll requires an array argument but was given a %s" (type_name v)

let pop (operand : Bson.t) =
  match Bson.as_float operand with
  | Some 1. -> taking ~code:14 "$pop" (fun l -> take (List.length l - 1) l)
  | Some -1. -> taking ~code:14 "$pop" (drop 1)
  | _ -> refuse 9 "$pop expects 1 or -1, found: %s" (Bson.to_string operand)

(* ---- all of them --------------------------------------------------------------------------- *)

let compile ?now name : Bson.t -> t =
  match name with
  | "$set" -> fun v -> puts (put v)
  | "$setOnInsert" -> fun v -> { change = (fun c old -> if c.insert then put v old else None); kind = Puts }
  | "$unset" -> fun _ -> puts (fun _ -> Some missing)
  | "$inc" -> fun v -> puts (arithmetic name Num.add v v)
  | "$mul" -> fun v -> puts (arithmetic name Num.mul (Option.value ~default:(Bson.Int 0) (Num.mul v (Int 0))) v)
  | "$min" -> fun v -> puts (keep_if (fun c -> c < 0) v)
  | "$max" -> fun v -> puts (keep_if (fun c -> c > 0) v)
  | "$bit" -> fun v -> puts (bit v)
  | "$currentDate" -> fun v -> puts (current_date now v)
  | "$push" -> push
  | "$addToSet" -> add_to_set
  | "$pull" -> pull
  | "$pullAll" -> pull_all
  | "$pop" -> pop
  | _ -> refuse 9 "Unknown modifier: %s. Expected a valid update modifier or pipeline-style update specified as an array" name

let rec find path names (v : Bson.t) =
  match (names, v) with
  | [], _ -> v
  | name :: rest, Document d -> ( match Bson.field name d with Some v -> find path rest v | None -> missing)
  | name :: rest, Array l when index name >= 0 -> ( match List.nth_opt l (index name) with Some v -> find path rest v | None -> missing)
  | name :: _, _ -> refuse 28 "cannot use the part (%s of %s) to traverse the element (%s)" name path (Bson.to_string v)

let rec through_array names (v : Bson.t) =
  match (names, v) with
  | _ :: _, Array _ -> true
  | name :: rest, Document d -> ( match Bson.field name d with Some v -> through_array rest v | None -> false)
  | _ -> false

let rename ~from ~into =
  let source = String.split_on_char '.' from and target = String.split_on_char '.' into in
  let change c _ =
    match find from source c.doc with
    | v when v == missing -> None
    | v ->
      if through_array source c.doc then refuse 2 "The source field cannot be an array element, '%s'" from;
      if through_array target c.doc then refuse 2 "The destination field cannot be an array element, '%s'" into;
      Some v
  in
  { change; kind = Puts }
