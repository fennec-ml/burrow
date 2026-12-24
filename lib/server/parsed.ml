open Burrow
open Query

let doc name v : Bson.t = Document [ (name, v) ]
let on field operator v = doc field (doc operator v)

let together : Bson.t list -> Bson.t = function [] -> Document [] | [ one ] -> one | several -> doc "$and" (Array several)

(* MongoDB has the kinds of conditions in an order of its own, those of one kind by the field they are about, and then by their parts. *)
let order =
  [ "$or"; "$and"; "$elemMatch"; "$elemMatch of values"; "$size"; "$eq"; "$lte"; "$lt"; "$gt"; "$gte"; "$regex"; "$mod"; "$exists"; "$in"; "$bitsAllSet";
    "$bitsAllClear"; "$bitsAnySet"; "$bitsAnyClear"; "$not"; "$nor"; "$type"; "$geoWithin"; "$within"; "$geoIntersects"; "$near"; "$nearSphere" ]

let kind name = Option.value ~default:(List.length order) (List.find_index (String.equal name) order)

let is_near : Bson.t -> bool = function Document [ (_, Document ((("$near" | "$nearSphere"), _) :: _)) ] -> true | _ -> false

let is_text : Bson.t -> bool = function Document [ ("$text", _) ] -> true | _ -> false

type place = { kind : int; field : string; parts : place list }

let rec place : Bson.t -> place = function
  | Document [ ("$text", _) ] -> { kind = max_int; field = ""; parts = [] }
  | Document [ ((("$and" | "$or" | "$nor") as name), Array conditions) ] -> { kind = kind name; field = ""; parts = List.map place conditions }
  | Document [ (field, Document [ ("$not", condition) ]) ] -> { kind = kind "$not"; field = ""; parts = [ place (doc field condition) ] }
  | Document [ (field, Document [ ("$elemMatch", (Document ((name, _) :: _ as conditions) as inner)) ]) ] ->
    if Bson.is_operator_key name && not (List.mem name [ "$and"; "$or"; "$nor" ]) then
      { kind = kind "$elemMatch of values"; field; parts = List.map (fun (operator, v) -> place (on "" operator v)) conditions }
    else { kind = kind "$elemMatch"; field; parts = [ place inner ] }
  | Document [ (field, Document ((operator, _) :: _)) ] when Bson.is_operator_key operator -> { kind = kind operator; field; parts = [] }
  | Document [ (name, _) ] -> { kind = kind name; field = ""; parts = [] }
  | _ -> { kind = List.length order; field = ""; parts = [] }

let by place conditions = List.map snd (List.stable_sort (fun (a, _) (b, _) -> compare a b) (List.map (fun c -> (place c, c)) conditions))
let sorted = by place

(* What is not so comes before all that is about a field, like what is about several of them. *)
let rec by_path : Bson.t -> Bson.t = function
  | Document [ ((("$and" | "$or" | "$nor") as name), Array conditions) ] ->
    let path condition = let { kind; field; parts } = place condition in (field, kind, parts) in
    doc name (Array (by path (List.map by_path conditions)))
  | Document [ (field, Document [ ("$elemMatch", inner) ]) ] -> on field "$elemMatch" (by_path inner)
  | condition -> condition

(* ---- what has to hold together, as a list: an empty one holds for every document --------------------------- *)

let never = doc "$alwaysFalse" (Int 1)
let is_never = function [ one ] -> Bson.equal one never | _ -> false

(* Those that a collation takes for one are one. A pattern is no text to it. *)
let distinct by l =
  let module Known = Set.Make (String) in
  let rec meant : Bson.t -> Bson.t = function
    | Document (("$regex", _) :: _) as pattern -> pattern
    | Document fields -> Document (List.map (fun (name, v) -> (name, meant v)) fields)
    | Array l -> Array (List.map meant l)
    | v -> Collation.value by v
  in
  let add (known, l) c = let key = Key_codec.encode (meant c) in if Known.mem key known then (known, l) else (Known.add key known, c :: l) in
  List.rev (snd (List.fold_left add (Known.empty, []) l))

let all by conditions = if List.exists (Bson.equal never) conditions then [ never ] else distinct by (sorted conditions)
let apart : Bson.t -> Bson.t list = function Document [] -> [] | Document [ ("$and", Array l) ] -> l | one -> [ one ]

(* what is not, about one field, or about several of its conditions *)
let not_ : Bson.t list -> Bson.t list = function
  | [] -> [ never ]
  | l when is_never l -> []
  | [ Document [ (field, (Document ((operator, _) :: _) as condition)) ] ]
    when Bson.is_operator_key operator && operator <> "$not" && not (Bson.is_operator_key field) ->
    [ on field "$not" condition ]
  | conditions -> [ doc "$nor" (Array [ together conditions ]) ]

let none by branches =
  match List.filter (fun branch -> not (is_never branch)) branches with
  | branches when List.mem [] branches -> [ never ]
  | [] -> []
  | several -> (
    match distinct by (sorted (List.map together several)) with
    | [ one ] -> not_ (apart one)
    | several -> [ doc "$nor" (Array several) ])

let regex field pattern options = doc field (Bson.Document (("$regex", String pattern) :: if options = "" then [] else [ ("$options", String options) ]))

(* in their order, and of those that a collation takes for one the first *)
let in_order by values =
  let rec once = function
    | ((a, _) as first) :: (b, _) :: rest when Bson.compare a b = 0 -> once (first :: rest)
    | (_, v) :: rest -> v :: once rest
    | [] -> []
  in
  once (List.stable_sort (fun (a, _) (b, _) -> Bson.compare a b) (List.map (fun v -> (Collation.value by v, v)) values))

let one_of by field values =
  match in_order by values with
  | [] -> never
  | [ Regex { pattern; options } ] -> regex field pattern options
  | [ v ] -> on field "$eq" v
  | several -> on field "$in" (Array several)

(* Several values of one field are one condition, which beside others stays an [$in] also if only one of them is left. *)
let any by branches =
  let nested = function [ Bson.Document [ ("$or", Array inner) ] ] -> List.map apart inner | branch -> [ branch ] in
  let branches = List.filter (fun branch -> not (is_never branch)) (List.concat_map nested branches) in
  let value = function
    | [ Bson.Document [ (field, Document [ ("$eq", v) ]) ] ] -> Either.Left (field, v)
    | [ Document [ (field, Document [ ("$regex", String pattern) ]) ] ] -> Left (field, Bson.Regex { pattern; options = "" })
    | [ Document [ (field, Document [ ("$regex", String pattern); (_, String options) ]) ] ] -> Left (field, Regex { pattern; options })
    | branch -> Right (together branch)
  in
  if branches = [] then [ never ]
  else if List.mem [] branches then []
  else
    let values, others = List.partition_map value branches in
    let fields = List.sort_uniq String.compare (List.map fst values) in
    let is_alone = others = [] && List.length fields = 1 in
    let of_field field =
      let said = List.filter_map (fun (f, v) -> if String.equal f field then Some v else None) values in
      match (said, in_order by said) with
      | _ :: _ :: _, [ v ] when not is_alone -> on field "$in" (Array [ v ])
      | _ -> one_of by field said
    in
    match distinct by (sorted (List.map of_field fields @ others)) with
    | [ one ] -> apart one
    | several -> [ doc "$or" (Array several) ]

(* ---- a selector ------------------------------------------------------------------------------------------------ *)

let as_list : Bson.t -> Bson.t list = function Array l -> l | v -> [ v ]

let codes v =
  let names, codes = List.partition (Bson.equal (String "number")) (as_list v) in
  Bson.Array (List.sort_uniq Bson.compare names @ List.map (fun code -> Bson.Int code) (List.sort_uniq Int.compare (List.concat_map Schema.type_codes codes)))

let positions operator v =
  match Matcher.node (Matcher.compile (on "bits" operator v)) with
  | Field (_, Bits { at; _ }) -> Bson.Array (List.map (fun bit -> Bson.Int bit) (List.sort_uniq Int.compare at))
  | _ -> v

let rec conditions_by by selector = all by (List.concat_map (part by) (Bson.fields selector))

and part by (name, (v : Bson.t)) : Bson.t list =
  match (name, v) with
  | "$comment", _ | "$expr", Bool true -> []
  | "$expr", Bool false -> [ never ]
  | "$and", Array l -> List.concat_map (conditions_by by) l
  | "$or", Array l -> any by (List.map (conditions_by by) l)
  | "$nor", Array l -> none by (List.map (conditions_by by) l)
  | "$where", String code -> [ doc name (Code code) ]
  | name, v when Bson.is_operator_key name -> [ doc name v ]
  | field, Regex { pattern; options } -> [ regex field pattern options ]
  (* the distances beside it belong to it *)
  | field, v when is_near (doc field v) -> [ doc field v ]
  | field, Document ((operator, _) :: _ as operators) when Bson.is_operator_key operator -> List.concat_map (operator_of by field operators) operators
  | field, v -> [ on field "$eq" v ]

and operator_of by field operators (operator, v) : Bson.t list =
  match (operator, v) with
  | "$options", _ -> []
  | "$regex", (String pattern | Regex { pattern; options = _ }) ->
    let given = match v with Regex { options; _ } -> options | _ -> "" in
    [ regex field pattern (match List.assoc_opt "$options" operators with Some (String options) -> options | _ -> given) ]
  | "$ne", v -> not_ [ on field "$eq" v ]
  | "$nin", v -> not_ (operator_of by field operators ("$in", v))
  | "$in", Array l -> [ one_of by field l ]
  | "$all", Array [] -> [ never ]
  | "$all", Array l -> List.concat_map (function Bson.Document [ ("$elemMatch", _) ] as v -> part by (field, v) | v -> [ on field "$eq" v ]) l
  | "$exists", v -> if Expr.truthy v then [ on field "$exists" (Bool true) ] else [ on field "$not" (doc "$exists" (Bool true)) ]
  | "$not", v -> not_ (all by (part by (field, v)))
  | "$type", v -> [ on field "$type" (codes v) ]
  | ("$bitsAllSet" | "$bitsAllClear" | "$bitsAnySet" | "$bitsAnyClear"), v -> [ on field operator (positions operator v) ]
  | "$elemMatch", (Document ((inner, _) :: _) as v) when Bson.is_operator_key inner && not (List.mem inner [ "$and"; "$or"; "$nor"; "$expr" ]) ->
    let of_one = function Bson.Document [ (_, Document fields) ] -> fields | _ -> [] in
    [ on field "$elemMatch" (Document (List.concat_map of_one (conditions_by by (doc "" v)))) ]
  | "$elemMatch", v -> [ on field "$elemMatch" (together (conditions_by by v)) ]
  | operator, v -> [ on field operator v ]

let conditions ?collation v = conditions_by collation v
let selector ?collation v = together (conditions ?collation v)

(* ---- one that searches texts --------------------------------------------------------------------------------- *)

let rec in_place_of_text condition : Bson.t -> Bson.t = function
  | Document fields ->
    let part = function
      | "$text", _ -> condition
      | (("$and" | "$or") as name), Bson.Array l -> (name, Bson.Array (List.map (in_place_of_text condition) l))
      | field -> field
    in
    Document (List.map part fields)
  | v -> v

let without_text = in_place_of_text ("$alwaysFalse", Int 1)
