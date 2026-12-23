open Burrow
open Query

let doc name v : Bson.t = Document [ (name, v) ]
let on field operator v = doc field (doc operator v)

let together : Bson.t list -> Bson.t = function [] -> Document [] | [ one ] -> one | several -> doc "$and" (Array several)

(* MongoDB has the kinds of conditions in an order of its own, and those of one kind by the fields they are about. *)
let order =
  [ "$or"; "$and"; "$elemMatch"; "$size"; "$eq"; "$lte"; "$lt"; "$gt"; "$gte"; "$regex"; "$mod"; "$exists"; "$in"; "$bitsAllSet"; "$bitsAllClear"; "$bitsAnySet";
    "$bitsAnyClear"; "$not"; "$nor"; "$type" ]

let place : Bson.t -> int * string = function
  | Document [ (field, Document ((operator, _) :: _)) ] when Bson.is_operator_key operator ->
    (Option.value ~default:(List.length order) (List.find_index (String.equal operator) order), field)
  | Document [ (name, _) ] -> (Option.value ~default:(List.length order) (List.find_index (String.equal name) order), "")
  | _ -> (List.length order, "")

let sorted conditions = List.stable_sort (fun a b -> compare (place a) (place b)) conditions
let as_list : Bson.t -> Bson.t list = function Array l -> l | v -> [ v ]

let codes : Bson.t -> Bson.t list = function String "number" as v -> [ v ] | v -> List.map (fun code -> Bson.Int code) (Schema.type_codes v)

(* what is not, about one field, or about several of its conditions *)
let not_ : Bson.t list -> Bson.t = function
  | [ Document [ (field, (Document ((operator, _) :: _) as condition)) ] ] when Bson.is_operator_key operator && not (Bson.is_operator_key field) -> on field "$not" condition
  | conditions -> doc "$nor" (Array [ together conditions ])

let rec conditions selector = sorted (List.concat_map part (Bson.fields selector))

and part (name, (v : Bson.t)) : Bson.t list =
  match (name, v) with
  | "$comment", _ -> []
  | "$and", Array l -> List.concat_map conditions l
  | "$or", Array [ one ] -> conditions one
  | "$or", Array l -> [ any (List.map (fun branch -> conditions branch) l) ]
  | "$nor", Array [ one ] -> [ not_ (conditions one) ]
  | "$nor", Array l -> [ doc "$nor" (Array (List.map (fun one -> together (conditions one)) l)) ]
  | name, v when Bson.is_operator_key name -> [ doc name v ]
  | field, Regex { pattern; options } -> [ regex field pattern options ]
  | field, Document ((operator, _) :: _ as operators) when Bson.is_operator_key operator -> List.concat_map (operator_of field operators) operators
  | field, v -> [ on field "$eq" v ]

(* one of several values of the same field is one condition *)
and any branches =
  let value = function [ Bson.Document [ (field, Document [ ("$eq", v) ]) ] ] -> Some (field, v) | _ -> None in
  match List.map value branches with
  | Some (field, _) :: _ as values when List.for_all (function Some (f, _) -> f = field | None -> false) values ->
    on field "$in" (Array (List.sort_uniq Bson.compare (List.map (fun v -> snd (Option.get v)) values)))
  | _ -> doc "$or" (Array (List.map together branches))

and regex field pattern options = doc field (Bson.Document (("$regex", String pattern) :: if options = "" then [] else [ ("$options", String options) ]))

and operator_of field operators (operator, v) : Bson.t list =
  match (operator, v) with
  | "$options", _ -> []
  | "$regex", (String pattern | Regex { pattern; options = _ }) ->
    let given = match v with Regex { options; _ } -> options | _ -> "" in
    [ regex field pattern (match List.assoc_opt "$options" operators with Some (String options) -> options | _ -> given) ]
  | "$ne", v -> [ on field "$not" (doc "$eq" v) ]
  | "$nin", v -> List.map (function Bson.Document [ (f, c) ] -> on f "$not" c | c -> c) (operator_of field operators ("$in", v))
  | "$in", Array [] -> [ doc "$alwaysFalse" (Int 1) ]
  | "$in", Array [ Regex _ ] -> part (field, List.hd (as_list v))
  | "$in", Array [ one ] -> [ on field "$eq" one ]
  | "$in", Array l -> [ on field "$in" (Array (List.sort_uniq Bson.compare l)) ]
  | "$all", Array l -> List.concat_map (function Bson.Document [ ("$elemMatch", _) ] as v -> part (field, v) | v -> [ on field "$eq" v ]) l
  | "$exists", v -> if Expr.truthy v then [ on field "$exists" (Bool true) ] else [ on field "$not" (doc "$exists" (Bool true)) ]
  | "$not", v -> [ not_ (sorted (part (field, v))) ]
  | "$type", v -> [ on field "$type" (Array (List.concat_map codes (as_list v))) ]
  | "$elemMatch", (Document ((inner, _) :: _) as v) when Bson.is_operator_key inner && not (List.mem inner [ "$and"; "$or"; "$nor"; "$expr" ]) ->
    let of_one = function Bson.Document [ (_, Document fields) ] -> fields | _ -> [] in
    [ on field "$elemMatch" (Document (List.concat_map of_one (conditions (doc "" v)))) ]
  | "$elemMatch", v -> [ on field "$elemMatch" (together (conditions v)) ]
  | operator, v -> [ on field operator v ]

let selector v = together (conditions v)
