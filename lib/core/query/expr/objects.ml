open Refused
open Term

let a_name = "a string as the name of the field"

(* in the place of the field of that name, or behind the others *)
let[@tail_mod_cons] rec put name v = function
  | [] -> [ (name, v) ]
  | (k, _) :: rest when String.equal k name -> (name, v) :: rest
  | field :: rest -> field :: put name v rest

let without name = List.filter (fun (k, _) -> not (String.equal k name))

(* where a name comes more than once, its last value in the place of the first *)
let last_of_each fields =
  let rec again = function [] -> false | (name, _) :: rest -> List.exists (fun (k, _) -> String.equal k name) rest || again rest in
  if List.compare_length_with fields 16 <= 0 && not (again fields) then fields
  else
    let values = Hashtbl.create 64 in
    List.iter (fun (name, v) -> Hashtbl.replace values name v) fields;
    let value (name, _) = let v = Hashtbl.find_opt values name in Hashtbl.remove values name; Option.map (fun v -> (name, v)) v in
    List.filter_map value fields

let get c =
  let c = late c in
  let name, input =
    match c.arg with
    | Document d when not (List.exists (fun (k, _) -> Bson.is_operator_key k) d) ->
      let parts = named c ~not_object:9 ~unknown:3041701 [ "field"; "input" ] in
      let name = need c 3041702 "field" parts in
      (name, need c 3041703 "input" parts)
    | e -> (build c e, build c (String "$$CURRENT"))
  in
  let name_of = function Bson.String s -> s | v -> needs 3041704 c.op a_name v in
  Computed
    (fun env ->
      let name = name_of (value env name) in
      match value env input with Document d -> Option.value ~default:missing (Bson.field name d) | v -> if nothing v then v else missing)

(* The name is no path but itself, dots and all, and written there. *)
let set c =
  let c = late c in
  let given = c.op = "$setField" in
  let parts = named c ~not_object:4161100 ~unknown:4161101 (if given then [ "field"; "input"; "value" ] else [ "field"; "input" ]) in
  ignore (need c 4161102 "field" parts);
  let v = if given then need c 4161103 "value" parts else Constant missing in
  let input = need c 4161109 "input" parts in
  let written = function
    | Bson.String s -> if Text.has s '\000' then refuse 9534700 "%s has a null byte in 'field'" c.op else s
    | v -> needs 4161107 c.op a_name v
  in
  let name =
    match List.assoc "field" (Bson.fields c.arg) with
    | String s when Bson.is_operator_key s ->
      refuse 4161108 "%s takes a name and no path: write {$literal: '%s'} if this is one" c.op s
    | Document [ (("$literal" | "$const"), v) ] -> written v
    | (Document (_ :: _) | Array _) as v -> needs 4161106 c.op a_name v
    | v -> written v
  in
  Computed
    (fun env ->
      match value env input with
      | Document d -> ( match value env v with v when v == missing -> Document (without name d) | v -> Document (put name v d))
      | v when nothing v -> Null
      | v -> needs 4161105 c.op "an object" v)

let to_array op = function
  | Bson.Document d -> Bson.Array (List.map (fun (name, v) -> Bson.Document [ ("k", str name); ("v", v) ]) d)
  | v -> needs 40390 op "an object" v

(* The first element says which of the two forms all must have. *)
let of_array op v =
  let name code zero : Bson.t -> string = function
    | String s -> if Text.has s '\000' then refuse zero "%s has a null byte in a name" op else s
    | v -> needs code op "strings as names" v
  in
  let pairs = "elements [k, v]" and fields = "elements {k, v}" in
  let pair : Bson.t -> _ = function
    | Array [ k; v ] -> (name 40395 4940400 k, v)
    | v -> needs (match v with Array _ -> 40397 | _ -> 40396) op pairs v
  in
  let field : Bson.t -> _ = function
    | Document ([ ("k", k); ("v", v) ] | [ ("v", v); ("k", k) ]) -> (name 40394 4940401 k, v)
    | v -> needs (match v with Document [ _; _ ] -> 40393 | Document _ -> 40392 | _ -> 40391) op fields v
  in
  match (v : Bson.t) with
  | Array [] -> Bson.Document []
  | Array (first :: _ as l) ->
    let read = match first with Array _ -> pair | Document _ -> field | v -> needs 40398 op pairs v in
    Document (last_of_each (List.map read l))
  | v -> needs 40386 op "an array" v

let find : string -> (call -> t) option = function
  | "$getField" -> Some get
  | "$setField" | "$unsetField" -> Some set
  | "$objectToArray" -> Some (unary_or_null to_array)
  | "$arrayToObject" -> Some (unary_or_null of_array)
  | _ -> None
