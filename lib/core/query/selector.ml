type condition =
  | Eq of Bson.t
  | Lt of Bson.t
  | Lte of Bson.t
  | Gt of Bson.t
  | Gte of Bson.t
  | In of Bson.t array * Pattern.t list
  | Regex of Pattern.t
  | Exists
  | Type of int list
  | Size of int
  | Mod of { divisor : int64; remainder : int64 }
  | Bits of { set : bool; all : bool; at : int list }
  | Not of condition list
  | Element of { inner : inner; test : Bson.t -> bool }
  | Place of Geo.t
  | Near of Geo.centre
  | Never
  | Collated of { by : Collation.t; condition : condition; keys : condition }
  | Beyond of { bound : Bson.t; below : bool; equal : bool }

and inner = Itself of condition list | Within of test

and test =
  | At of { path : Path.t; opens : bool; missing : bool; holds : Bson.t -> bool; condition : condition }
  | All of test list
  | Any of test list
  | Not_all of test list
  | None_of of test list
  | Whole of (Bson.t -> bool)
  | Value of { path : Path.t; missing : bool; expr : Expr.t; condition : condition }
  | Asks of Expr.t
  | Runs of Script.condition

type node =
  | Field of string * condition
  | And of node list
  | Or of node list
  | Nor of node list
  | Text of Text_index.asked
  | Doc of { reads : string list option; test : test; known : node option }

let whole ?reads holds = Doc { reads; test = Whole holds; known = None }

(* ---- a value against a condition: what the condition alone says is found out once ----------- *)

(* A range holds values of its own type only, unless it is bounded by the ends of the order, and no NaN but the one it begins or
   ends with. *)
let range (bound : Bson.t) fits : Bson.t -> bool =
  match bound with
  | Min_key | Max_key -> fun v -> fits (Bson.compare v bound)
  | _ ->
    let rank = Bson.type_rank bound and to_nan = Num.is_nan bound in
    fun v -> Bson.type_rank v = rank && match Bson.compare v bound with 0 -> fits 0 | c -> fits c && not (to_nan || Num.is_nan v)

(* whether it is among values that are sorted, from [lo] and before [hi] *)
let rec among values lo hi v =
  lo < hi
  &&
  let mid = (lo + hi) / 2 in
  match Bson.compare v (Array.unsafe_get values mid) with 0 -> true | c -> if c < 0 then among values lo mid v else among values (mid + 1) hi v

(* the whole number that $mod sees *)
let truncated (v : Bson.t) =
  match v with
  | Float f -> Num.to_int64 (Float (Float.trunc f))
  | Decimal128 _ -> Decimal.to_int64 (Bson.decimal v)
  | v -> Num.to_int64 v

(* what bit a value has at a position, if it has bits; a number goes on with its sign *)
let bit (v : Bson.t) : (int -> bool) option =
  match v with
  | Binary { subtype; data } ->
    let data = Bson.payload ~subtype data in
    Some (fun p -> p / 8 < String.length data && Char.code data.[p / 8] lsr (p land 7) land 1 = 1)
  | v -> Option.map (fun n p -> Int64.logand (Int64.shift_right n (min p 63)) 1L = 1L) (Num.to_int64 v)

let matches_pattern p (v : Bson.t) =
  match v with
  | String s | Symbol s -> Pattern.matches p s
  | Regex { pattern; options } -> Pattern.source p = (pattern, options)
  | _ -> false

let rec meets : condition -> Bson.t -> bool = function
  | Eq x -> fun v -> Bson.equal x v
  | Lt x -> range x (fun c -> c < 0)
  | Lte x -> range x (fun c -> c <= 0)
  | Gt x -> range x (fun c -> c > 0)
  | Gte x -> range x (fun c -> c >= 0)
  | In (values, []) -> fun v -> among values 0 (Array.length values) v
  | In (values, patterns) -> fun v -> among values 0 (Array.length values) v || List.exists (fun p -> matches_pattern p v) patterns
  | Regex p -> fun v -> matches_pattern p v
  | Exists -> fun _ -> true
  | Type codes -> fun v -> List.memq (Schema.type_code v) codes
  | Size n -> ( function Array l -> List.compare_length_with l n = 0 | _ -> false)
  | Mod { divisor; remainder } -> fun v -> ( match truncated v with Some n -> Int64.rem n divisor = remainder | None -> false)
  | Bits { set; all; at } -> (
    fun v ->
      match bit v with
      | Some bit -> if all then List.for_all (fun p -> bit p = set) at else List.exists (fun p -> bit p = set) at
      | None -> false)
  | Not conditions -> let test = holds conditions in fun v -> not (test v)
  | Element { test; _ } -> ( function Array l -> List.exists test l | _ -> false)
  | Place p -> p.holds
  | Near _ | Never -> fun _ -> false
  | Collated { by; keys = In (values, (_ :: _ as patterns)); _ } ->
    let test = seen by (In (values, [])) in
    fun v -> test v || List.exists (fun p -> matches_pattern p v) patterns
  | Collated { by; keys; _ } -> seen by keys
  | Beyond { bound; below; equal } -> fun v -> ( match Bson.compare v bound with 0 -> equal | c -> c < 0 = below)

(* Only a value of the same kind as the constant can have a text that matters. *)
and seen by keys =
  let test = meets keys and is_deep = function Bson.Array _ | Document _ -> true | _ -> false in
  let deep = match keys with Eq v | Lt v | Lte v | Gt v | Gte v | Beyond { bound = v; _ } -> is_deep v | In (values, _) -> Array.exists is_deep values | _ -> false in
  function
  | (String _ | Symbol _) as v -> test (Collation.value (Some by) v)
  | (Array _ | Document _) as v when deep -> test (Collation.value (Some by) v)
  | v -> test v

and holds conditions = Schema.all (List.map meets conditions)

(* To a comparison a missing field is null, and to that of an expression it comes before null. *)
let rec missing = function
  | Not l -> not (List.for_all missing l)
  | Collated { condition = Beyond _ as c; _ } -> missing c
  | Beyond { bound; below; _ } -> below <> (bound = Min_key)
  | (Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In _ | Collated _) as c -> meets c Null
  | _ -> false

let opens = function Exists | Size _ | Element _ | Place _ | Near _ -> false | _ -> true

(* What is computed can fail, so MongoDB asks for it last, wherever it is written: the other conditions can say which documents it is made for. *)
let rec computes = function
  | Asks _ | Runs _ -> true
  | All l | Any l | Not_all l | None_of l -> List.exists computes l
  | At _ | Value _ | Whole _ -> false

(* ---- texts in the order of a collation ------------------------------------------- *)

let equal v = Eq v

let compared collation make v =
  match collation with
  | Some by when Collation.has_text v -> Collated { by; condition = make v; keys = make (Collation.value collation v) }
  | _ -> make v

(* Of several that the collation takes for the same the first one is there. *)
let one_of collation values patterns =
  match collation with
  | Some by when List.exists Collation.has_text values ->
    let keyed = List.stable_sort (fun (a, _) (b, _) -> Bson.compare a b) (List.map (fun v -> (Collation.value collation v, v)) values) in
    let add all (key, v) = match all with (last, _) :: _ when Bson.equal last key -> all | _ -> (key, v) :: all in
    let keys, values = List.split (List.rev (List.fold_left add [] keyed)) in
    Collated { by; condition = In (Array.of_list values, patterns); keys = In (Array.of_list keys, patterns) }
  | _ -> In (Array.of_list (List.sort_uniq Bson.compare values), patterns)

(* as it was written, and by what it compares *)
let written = function Collated { by; condition; _ } -> (condition, Some by) | c -> (c, None)

(* Values with the sort keys of a collation in the place of their texts are asked with those of the same one, and else for nothing that is
   about texts. *)
let of_keys collation c =
  match c with
  | Collated { keys = In (_, _ :: _); _ } -> None
  | Collated { by; keys; _ } -> if Collation.same collation (Some by) then Some keys else None
  | _ when Option.is_none collation -> Some c
  | Regex _ | In (_, _ :: _) -> None
  | Eq v | Lt v | Lte v | Gt v | Gte v | Beyond { bound = v; _ } when Collation.has_text v -> None
  | In (values, _) when Array.exists Collation.has_text values -> None
  | c -> Some c

let of_entries collation c =
  let check v = ignore (Collation.entry collation v : Bson.t) in
  let found = of_keys collation c in
  (match (found, c) with
   | Some _, Collated { condition = Eq v | Lt v | Lte v | Gt v | Gte v | Beyond { bound = v; _ }; _ } -> check v
   | Some _, Collated { condition = In (values, _); _ } -> Array.iter check values
   | _ -> ());
  found

let values ?collation c =
  match of_keys collation c with Some (Eq v) -> Some [ v ] | Some (In (values, [])) -> Some (Array.to_list values) | _ -> None

(* ---- what MongoDB makes of a selector before it asks ----------------------------

   That shows in what $ stands for, and in what an upsert takes from the selector. [And []] is met by every document and
   [Or []] by none. *)

let rec simplify node =
  match node with
  | Field (path, c) -> (
    match (foregone c, c) with
    | Some true, _ -> And []
    | Some false, _ -> Or []
    | None, In ([| v |], []) -> Field (path, Eq v)
    | None, Collated { by; condition = In ([| v |], []); _ } -> Field (path, compared (Some by) equal v)
    | None, In ([||], [ p ]) -> Field (path, Regex p)
    | None, _ -> node)
  | And l -> (
    let others, ands = List.partition_map (fun n -> match simplify n with And l -> Right l | n -> Left n) l in
    match others @ List.concat ands with
    | [ one ] -> one
    | l -> if List.exists (function Or [] -> true | _ -> false) l then Or [] else And l)
  | Or l -> (
    let others, ors = List.partition_map (fun n -> match simplify n with Or l -> Right l | n -> Left n) l in
    match others @ List.concat ors with
    | [ one ] -> one
    (* only of single values: an [$in] that is there already stays a condition of its own *)
    | Field (path, _) :: _ as l when List.for_all (function Field (p, (Eq _ | Regex _ | Collated { condition = Eq _; _ })) -> String.equal p path | _ -> false) l ->
      let conditions = List.filter_map (function Field (_, c) -> Some (written c) | _ -> None) l in
      let values = List.filter_map (function Eq v, _ -> Some v | _ -> None) conditions in
      let patterns = List.filter_map (function Regex p, _ -> Some p | _ -> None) conditions in
      simplify (Field (path, one_of (List.find_map snd conditions) values patterns))
    | l -> if List.exists (function And [] -> true | _ -> false) l then And [] else Or l)
  | Nor l -> ( match simplify (Or l) with And [] -> Or [] | Or [] -> And [] | _ -> node)
  | Text _ | Doc _ -> node

(* the answer of a condition that has the same one for every value *)
and foregone = function
  | Never | In ([||], []) -> Some false
  | Not l ->
    let answers = List.map foregone l in
    if List.mem (Some false) answers then Some true else if List.for_all (( = ) (Some true)) answers then Some false else None
  | Element { inner = Itself l; _ } when List.exists (fun c -> foregone c = Some false) l -> Some false
  | _ -> None
