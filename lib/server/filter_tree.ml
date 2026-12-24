open Burrow
open Query

(* a line, and what is below it *)
type t = { line : string; parts : t list; fate : fate }

(* an index can go by it, or by that if it can go by all of its parts, or not at all *)
and fate = Fine | By_parts | Refused

let fine line = { line; parts = []; fate = Fine }
let refused ?(parts = []) line = { line; parts; fate = Refused }
let all parts = { line = "$and"; parts; fate = By_parts }
let not_ part = refused "$not" ~parts:[ part ]
let as_one = function [ part ] -> part | parts -> all parts

let value = Message.brief ~most:max_int
let about field what = field ^ " " ^ what
let regex field (pattern, options) = refused (about field (Printf.sprintf "regex /%s/%s" pattern options))

let equal field : Bson.t -> t = function Regex { pattern; options } -> regex field (pattern, options) | v -> fine (about field ("$eq " ^ value v))

(* the patterns come behind all values *)
let among field l =
  let patterns, values = List.partition (function Bson.Regex _ -> true | _ -> false) l in
  fine (about field (Printf.sprintf "$in [ %s%s]" (String.concat " " (List.map value values)) (String.concat "" (List.map (fun p -> value p ^ " ") patterns))))

let whole v = Option.value ~default:0L (Selector.truncated v)
let numbers l = String.concat ", " (List.map (fun v -> Int64.to_string (whole v)) l)
let numbered l = value (Document (List.mapi (fun at v -> (string_of_int at, v)) l))

(* the kinds of a [$type], and the bits of a mask, are read as for [explain] *)
let as_read operator v =
  match Parsed.conditions (Parsed.on "a" operator v) with [ Document [ (_, Document [ (_, Array l) ]) ] ] -> l | _ -> []

(* a sample is a comparison with a number that is new for each document *)
let sample v =
  let constant v = Printf.sprintf "{$const: %s}" (Message.closely v) in
  match Num.to_float v with
  | (0. | 1.) as rate -> "$expr " ^ constant (Bool (rate = 1.))
  | rate -> Printf.sprintf "$expr {$lt: [{$rand: {}}, %s]}" (constant (Float rate))

(* It is of the elements themselves, and not of fields that they have. *)
let is_of_values = function (name, _) :: _ -> Bson.is_operator_key name && not (List.mem name [ "$and"; "$or"; "$nor" ]) | [] -> false

let rec selector v = as_one (List.concat_map condition (Bson.fields v))

and condition (name, (v : Bson.t)) =
  match v with
  | _ when name = "$comment" -> []
  | Array l when List.mem name [ "$and"; "$or" ] -> [ { line = name; parts = List.map selector l; fate = By_parts } ]
  | Array l when name = "$nor" -> [ refused name ~parts:(List.map selector l) ]
  | _ when name = "$sampleRate" -> [ refused (sample v) ]
  | _ when Bson.is_operator_key name -> [ refused (Printf.sprintf "%s: %s" name (value v)) ]
  | Document ((operator, _) :: _ as asked) when Bson.is_operator_key operator -> about_field name asked
  | v -> [ equal name v ]

and about_field field asked =
  let one (operator, (v : Bson.t)) =
    match (operator, v) with
    | "$options", _ -> []
    | ("$eq" | "$gt" | "$gte" | "$lt" | "$lte"), v -> [ fine (about field (operator ^ " " ^ value v)) ]
    | "$ne", v -> [ not_ (equal field v) ]
    | "$in", Array l -> [ among field l ]
    | "$nin", Array l -> [ not_ (among field l) ]
    | "$exists", v -> let there = fine (about field "exists") in [ (if Expr.truthy v then there else not_ there) ]
    | "$not", Regex { pattern; options } -> [ not_ (regex field (pattern, options)) ]
    | "$not", v -> [ not_ (all (about_field field (Bson.fields v))) ]
    | "$all", Array [] -> [ refused "$alwaysFalse: 1" ]
    | "$all", Array l -> [ all (List.concat_map (function Bson.Document [ ("$elemMatch", _) ] as v -> condition (field, v) | v -> [ equal field v ]) l) ]
    | "$elemMatch", Document asked when is_of_values asked -> [ refused (about field "$elemMatch (value)") ~parts:(about_field "" asked) ]
    | "$elemMatch", v -> [ refused (about field "$elemMatch (obj)") ~parts:[ selector v ] ]
    | "$regex", (String pattern | Regex { pattern; _ }) ->
      let own = match v with Regex { options; _ } -> options | _ -> "" in
      [ regex field (pattern, match List.assoc_opt "$options" asked with Some (String options) -> options | _ -> own) ]
    | "$type", v -> [ fine (about field ("$type: " ^ numbered (as_read operator v))) ]
    | "$size", v -> [ refused (about field (Printf.sprintf "$size : %Ld" (whole v))) ]
    | "$mod", Array (divisor :: rest :: _) -> [ refused (about field (Printf.sprintf "mod %Ld %% x == %Ld" (whole divisor) (whole rest))) ]
    | ("$bitsAllSet" | "$bitsAllClear" | "$bitsAnySet" | "$bitsAnyClear"), v ->
      let bits = match v with Array l -> l | v -> as_read operator v in
      [ refused (about field (Printf.sprintf "%s: [%s]" operator (numbers bits))) ]
    | ("$geoWithin" | "$within" | "$geoIntersects"), v -> [ fine ("GEO raw = " ^ value (Parsed.on field operator v)) ]
    | operator, v -> [ refused (about field (operator ^ " " ^ value v)) ]
  in
  List.concat_map one asked

let rec first_refused t = match t.fate with Fine -> None | By_parts -> List.find_map first_refused t.parts | Refused -> Some t

let refused v =
  let b = Buffer.create 64 in
  let rec draw above t =
    List.iter (Buffer.add_string b) [ above; t.line; "\n" ];
    List.iter (draw (above ^ "    ")) t.parts
  in
  Option.iter (draw "") (first_refused (selector v));
  Buffer.contents b
