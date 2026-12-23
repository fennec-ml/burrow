open Refused

let missing = Fold.missing

type context = { doc : Bson.t; insert : bool; matched : int option; mutable wide : ((string * Bson.t) list * Bson.t Wide.t) list }
type place = Top | Under of place * string | Nth of place * int
type kind = Puts | Takes | Pushes of (int -> bool)
type t = { change : context -> place -> Bson.t -> Bson.t option; kind : kind }

let context ?matched ~insert doc = { doc; insert; matched; wide = [] }

(* longer than every array, and still an Int in JavaScript *)
let endless = 1_000_000_000

let index name =
  let digit n c = (n *. 10.) +. float (Char.code c - 48) in
  if name = "" || String.exists (fun c -> c < '0' || c > '9') name then -1
  else match String.fold_left digit 0. name with n when n > 4294967295. -> -1 | n -> int_of_float (Float.min n (float endless))

let puts change = { change = (fun _ _ v -> change v); kind = Puts }
let type_name v = if v == missing then "missing" else Schema.type_name v

let name = function Top -> "" | Under (_, name) -> name | Nth (_, i) -> string_of_int i
let rec path = function Top -> "" | Under (Top, name) -> name | (Under (above, _) | Nth (above, _)) as place -> path above ^ "." ^ name place
let id c = Option.fold ~none:"no id" ~some:(fun id -> "_id: " ^ Bson.to_string id) (Bson.get c.doc "_id")

(* ---- values ------------------------------------------------------------------------- *)

let put v old = if old != missing && Bson.same v old then None else Some v

let keep_if better collation v =
  let seen = Collation.value collation v in
  fun old -> if old == missing || better (Bson.compare seen (Collation.value collation old)) then Some v else None

(* A number stays what it was if the new one is of the same kind and equal to it. NaN equals nothing. *)
let number (v : Bson.t) (old : Bson.t) =
  let equal =
    match (v, old) with
    | Float a, Float b -> a = b
    | Decimal128 a, Decimal128 _ -> a <> "NaN" && Bson.equal v old
    | _ -> Bson.same v old
  in
  if equal then None else Some v

let arithmetic operator ~verb ~path combine absent by =
  if not (Num.is_number by) then refuse 14 "Cannot %s with non-numeric argument: {%s: %s}" verb path (Bson.to_string by);
  let too_large c (v : Bson.t) =
    let shown = match v with Int64 n -> Printf.sprintf "(NumberLong)%Ld" n | v -> "(NumberInt)" ^ Bson.to_string v in
    refuse 2 "Failed to apply %s operations to current value (%s) for document {%s}" operator shown (id c)
  in
  let change c place v =
    if v == missing then Some absent
    else if not (Num.is_number v) then
      refuse 14 "Cannot apply %s to a value of non-numeric type. {%s} has the field '%s' of non-numeric type %s" operator (id c) (name place)
        (type_name v)
    else match combine v by with Some w -> number w v | None -> too_large c v
  in
  { change; kind = Puts }

let bit (operand : Bson.t) =
  let operation (name, (by : Bson.t)) =
    let f =
      match name with
      | "and" -> Int64.logand
      | "or" -> Int64.logor
      | "xor" -> Int64.logxor
      | _ -> refuse 2 "The $bit modifier only supports 'and', 'or', and 'xor', not '%s' which is an unknown operator: {%s: %s}" name name (Bson.to_string by)
    in
    match by with
    | Int _ | Int64 _ -> (f, by)
    | _ -> refuse 2 "The $bit modifier field must be an Integer(32/64 bit); a '%s' is not supported here: {%s: %s}" (type_name by) name (Bson.to_string by)
  in
  let operations =
    match operand with
    | Document (_ :: _ as l) -> List.map operation l
    | Document [] -> refuse 2 "You must pass in at least one bitwise operation. The format is: {$bit: {field: {and/or/xor: #}}"
    | _ -> refuse 2 "The $bit modifier is not compatible with a %s. You must pass in an embedded document: {$bit: {field: {and/or/xor: #}}" (type_name operand)
  in
  let long c place : Bson.t -> int64 = function
    | Int n -> Int64.of_int n
    | Int64 n -> n
    | v -> refuse 2 "Cannot apply $bit to a value of non-integral type.%s has the field %s of non-integer type %s" (id c) (name place) (type_name v)
  in
  let apply c place v (f, by) : Bson.t =
    let r = f (long c place v) (long c place by) in
    match (v, by) with Bson.Int _, Bson.Int _ -> Int (Int64.to_int r) | _ -> Int64 r
  in
  { change = (fun c place old -> put (List.fold_left (apply c place) (if old == missing then Bson.Int 0 else old) operations) old); kind = Puts }

let current_date now (operand : Bson.t) =
  match operand with
  | Bool _ | Document [ ("$type", String "date") ] -> fun _ -> Some (Bson.Date (match now with Some ms -> ms | None -> !Calendar.now ()))
  | Document [ ("$type", String "timestamp") ] ->
    fun _ -> Some (match now with Some ms -> Timestamp { t = Int64.to_int (Int64.div ms 1000L); i = 1 } | None -> Calendar.timestamp ())
  | Document d -> (
    match List.find_opt (fun (name, _) -> name <> "$type") d with
    | Some (name, _) -> refuse 2 "Unrecognized $currentDate option: %s" name
    | None -> refuse 2 "The '$type' string field is required to be 'date' or 'timestamp': {$currentDate: {field : {$type: 'date'}}}")
  | _ ->
    refuse 2 "%s is not valid type for $currentDate. Please use a boolean ('true') or a $type expression ({$type: 'timestamp/date'})." (type_name operand)

(* ---- arrays ---------------------------------------------------------------------------- *)

let[@tail_mod_cons] rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l

(* there are none where nothing is *)
let elements ~wrong c place (v : Bson.t) = match v with Array l -> l | _ when v == missing -> [] | _ -> wrong c place (type_name v)

let rec uses name (selector : Bson.t) =
  match selector with
  | Document l -> List.exists (fun (k, v) -> match k with "$and" | "$or" | "$nor" -> uses name v | _ -> String.equal k name) l
  | Array l -> List.exists (uses name) l
  | _ -> false

let selector ?collation spec =
  let ban code name = refuse code "%s is not allowed in this context" name in
  List.iter (fun (name, code) -> if uses name spec then ban code name) [ ("$expr", 224); ("$jsonSchema", 224); ("$text", 2) ];
  let selector = Matcher.compile ~vars:{ Vars.none with collation } spec in
  if Matcher.near selector <> None then ban 5626500 "$near";
  selector

let each ~wrong : Bson.t -> Bson.t list = function Array l -> l | v -> wrong (type_name v)

(* What a document has at a path, for sorting. An array is taken whole, and one of its elements by a number without zeros. *)
let rec at names (v : Bson.t) =
  let below rest = function Some v -> at rest v | None -> Bson.Null in
  match (names, v) with
  | [], _ -> v
  | name :: rest, Document d -> below rest (Bson.field name d)
  | name :: rest, Array l when index name >= 0 && string_of_int (index name) = name -> below rest (List.nth_opt l (index name))
  | _ -> Null

let sorting collation (order : Bson.t) =
  let direction what v =
    match Bson.as_float v with Some 1. -> Fun.id | Some -1. -> Int.neg | _ -> refuse 2 "The %s element value must be either 1 or -1" what
  in
  match order with
  | Document [] -> refuse 2 "The sort pattern is empty when it should be a set of fields."
  | Document fields ->
    let field (path, v) =
      Path.check_length path;
      let names = String.split_on_char '.' path in
      if path = "" then refuse 2 "The sort field cannot be empty";
      if List.mem "" names then refuse 2 "The sort field is a dotted field but has an empty part: %s" path;
      (names, direction "sort" v)
    in
    let fields = List.map field fields in
    let key (e : Bson.t) = Collation.values collation (List.map (fun (names, _) -> match e with Document _ -> at names e | _ -> Bson.Null) fields) in
    let rec compare fields a b =
      match (fields, a, b) with
      | (_, turn) :: fields, x :: a, y :: b -> ( match Bson.compare x y with 0 -> compare fields a b | c -> turn c)
      | _ -> 0
    in
    fun l -> List.map (fun e -> (key e, e)) l |> List.stable_sort (fun (a, _) (b, _) -> compare fields a b) |> List.map snd
  | v when Num.is_number v ->
    let turn = direction "$sort" v in
    let sort seen l = List.stable_sort (fun a b -> turn (Bson.compare (seen a) (seen b))) l in
    if Option.is_none collation then sort Fun.id else fun l -> List.map snd (sort fst (List.map (fun e -> (Collation.value collation e, e)) l))
  | _ -> refuse 2 "The $sort is invalid: use 1/-1 to sort the whole element, or {field:1/-1} to sort embedded fields"

let count ~wrong v =
  match Num.to_int64 v with
  | Some n -> Int64.to_int (Int64.max (Int64.of_int (-endless)) (Int64.min (Int64.of_int endless) n))
  | None -> wrong (type_name v)

(* before the one at this position of [n], which is counted from the end if it is negative *)
let put_in values position n l =
  if position >= n then l @ values
  else
    let position = if position < 0 then max 0 (n + position) else position in
    take position l @ values @ drop position l

let rec check_clauses before = function
  | [] -> ()
  | (("$each" | "$slice" | "$sort" | "$position") as name, _) :: rest ->
    if List.mem name before then refuse 2 "Only one %s is supported." name;
    check_clauses (name :: before) rest
  | (name, _) :: _ -> refuse 2 "Unrecognized clause in $push: %s" name

let push collation (operand : Bson.t) =
  let values, clauses =
    match operand with
    | Document d when List.mem_assoc "$each" d ->
      check_clauses [] d;
      (each ~wrong:(fun kind -> refuse 2 "The argument to $each in $push must be an array but it was of type: %s" kind) (List.assoc "$each" d), d)
    | v -> ([ v ], [])
  in
  let clause name read = Option.map read (List.assoc_opt name clauses) in
  let slice = clause "$slice" (count ~wrong:(fun kind -> refuse 2 "The value for $slice must be an integer value but was given type: %s" kind)) in
  let sort = clause "$sort" (sorting collation) in
  let position = clause "$position" (count ~wrong:(fun kind -> refuse 2 "The value for $position must be an integer value, not of type: %s" kind)) in
  let more = List.length values in
  let cuts n = match slice with Some most -> n + more > abs most | None -> false in
  let wrong c place kind = refuse 2 "The field '%s' must be an array but is of type %s in document {%s}" (path place) kind (id c) in
  let change c place v =
    let l = elements ~wrong c place v in
    let n = List.length l in
    if more = 0 && Option.is_none sort && (not (cuts n)) && v != missing then None
    else if more = 0 && n = 0 && v != missing then Some v
    else
      let l = match position with Some position -> put_in values position n l | None -> l @ values in
      let l = match sort with Some sort -> sort l | None -> l in
      Some (Bson.Array (match slice with Some most when cuts n -> if most < 0 then drop (n + more + most) l else take most l | _ -> l))
  in
  let at_end n = n > 0 && Option.is_none sort && (match position with Some p -> p > n | None -> true) && not (cuts n) in
  { change; kind = Pushes at_end }

let add_to_set collation (operand : Bson.t) =
  let values =
    match operand with
    | Document [ ("$each", v) ] -> each ~wrong:(fun kind -> refuse 14 "The argument to $each in $addToSet must be an array but it was of type %s" kind) v
    | Document (("$each", _) :: _) -> refuse 2 "Found unexpected fields after $each in $addToSet: %s" (Bson.to_string operand)
    | v -> [ v ]
  in
  let wrong _ place = refuse 2 "Cannot apply $addToSet to non-array field. Field named '%s' has non-array type %s" (name place) in
  let values = List.map (fun v -> (Collation.value collation v, v)) values in
  let new_in l =
    let l = Collation.values collation l in
    if Wide.few values then
      let add added ((seen, _) as v) = if List.exists (Bson.equal seen) l || List.exists (fun (other, _) -> Bson.equal seen other) added then added else v :: added in
      List.rev_map snd (List.fold_left add [] values)
    else
      let there = Fold.table l in
      List.filter_map (fun (seen, v) -> if Fold.Table.mem there seen then None else (Fold.Table.add there seen (); Some v)) values
  in
  let change c place v =
    let l = elements ~wrong c place v in
    match new_in l with [] when v != missing -> None | added -> Some (Bson.Array (l @ added))
  in
  { change; kind = Pushes (fun _ -> true) }

let taking ~wrong f =
  let change c place v =
    let l = elements ~wrong c place v in
    let kept = f l in
    if List.compare_lengths l kept = 0 then None else Some (Bson.Array kept)
  in
  { change; kind = Takes }

let without test = taking ~wrong:(fun _ _ _ -> refuse 2 "Cannot apply $pull to a non-array value") (List.filter (fun e -> not (test e)))

(* A condition is asked of a field that holds the element, a selector of an element that is a document. *)
let pull collation (operand : Bson.t) =
  let selector = selector ?collation in
  without
    (match operand with
     | _ when Matcher.is_condition operand -> let field = selector (Document [ ("", operand) ]) in fun e -> Matcher.matches field (Document [ ("", e) ])
     | Document _ -> let selector = selector operand in (function Bson.Document _ as e -> Matcher.matches selector e | _ -> false)
     | _ -> let seen = Collation.value collation operand in fun e -> Bson.equal seen (Collation.value collation e))

let pull_all collation : Bson.t -> t = function
  | Array l ->
    let l = Collation.values collation l in
    let is_one = Fold.among l in
    without (fun e -> is_one (Collation.value collation e))
  | v -> refuse 2 "$pullAll requires an array argument but was given a %s" (type_name v)

let pop ~path:asked (operand : Bson.t) =
  let wrong _ place = refuse 14 "Path '%s' contains an element of non-array type '%s'" (path place) in
  match Num.exactly asked operand with
  | 1L -> taking ~wrong (fun l -> take (List.length l - 1) l)
  | -1L -> taking ~wrong (drop 1)
  | _ -> refuse 9 "$pop expects 1 or -1, found: %s" (Bson.to_string operand)

(* ---- all of them --------------------------------------------------------------------------- *)

let compile ?now ?collation name : path:string -> Bson.t -> t =
  let anywhere f ~path:_ v = f v in
  match name with
  | "$set" -> anywhere (fun v -> puts (put v))
  | "$setOnInsert" -> anywhere (fun v -> { change = (fun c _ old -> if c.insert then put v old else None); kind = Puts })
  | "$unset" -> anywhere (fun _ -> puts (fun _ -> Some missing))
  | "$inc" -> fun ~path v -> arithmetic name ~verb:"increment" ~path Num.add v v
  | "$mul" -> fun ~path v -> arithmetic name ~verb:"multiply" ~path Num.mul (Option.value ~default:(Bson.Int 0) (Num.mul v (Int 0))) v
  | "$min" -> anywhere (fun v -> puts (keep_if (fun c -> c < 0) collation v))
  | "$max" -> anywhere (fun v -> puts (keep_if (fun c -> c > 0) collation v))
  | "$bit" -> anywhere bit
  | "$currentDate" -> anywhere (fun v -> puts (current_date now v))
  | "$push" -> anywhere (push collation)
  | "$addToSet" -> anywhere (add_to_set collation)
  | "$pull" -> anywhere (pull collation)
  | "$pullAll" -> anywhere (pull_all collation)
  | "$pop" -> pop
  | _ -> refuse 9 "Unknown modifier: %s. Expected a valid update modifier or pipeline-style update specified as an array" name

(* As many names may be looked for as a document has, so one with many fields gets a table. *)
let field c name fields =
  if Wide.few fields then Bson.field name fields
  else begin
    let there =
      match List.assq_opt fields c.wide with
      | Some there -> there
      | None -> let there = Wide.of_fields fields in c.wide <- (fields, there) :: c.wide; there
    in
    match Wide.find there name with At (_, v) -> Some v | Nowhere -> None
  end

(* [above] is the name of [v] itself *)
let rec find c path ?(above = "") names (v : Bson.t) =
  let below name rest = function Some v -> find c path ~above:name rest v | None -> missing in
  match (names, v) with
  | [], _ -> v
  | name :: rest, Document d -> below name rest (field c name d)
  | name :: rest, Array l when index name >= 0 -> below name rest (List.nth_opt l (index name))
  | _ -> refuse 28 "cannot use the part (%s of %s) to traverse the element ({%s: %s})" above path above (Bson.to_string v)

let rec array_within c ?(above = "") names (v : Bson.t) =
  match (names, v) with
  | _ :: _, Array _ -> Some above
  | name :: rest, Document d -> Option.bind (field c name d) (array_within c ~above:name rest)
  | _ -> None

let rename ~from ~into =
  let source = String.split_on_char '.' from and target = String.split_on_char '.' into in
  let change c _ _ =
    let not_in_an_array which path names =
      match array_within c names c.doc with
      | Some array -> refuse 2 "The %s field cannot be an array element, '%s' in doc with %s has an array field called '%s'" which path (id c) array
      | None -> ()
    in
    match find c from source c.doc with
    | v when v == missing -> None
    | v ->
      not_in_an_array "source" from source;
      not_in_an_array "destination" into target;
      Some v
  in
  { change; kind = Puts }
