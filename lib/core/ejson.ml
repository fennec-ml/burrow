(* MongoDB's extended JSON, as its specification has it. In the canonical form every number is a string with its type
   ($numberInt, $numberLong, $numberDouble), so that nothing is lost whatever reads it. Both forms are read, and what is in
   neither is a plain document. *)

module J = Json
open Bson

(* 5.0 is no int *)
let double_string f =
  let s = Bson.float_to_string f in
  if String.for_all (function '0' .. '9' | '-' -> true | _ -> false) s then s ^ ".0" else s

(* ---- Bson.t -> canonical extended-JSON AST ------------------------------- *)

(* an [int] has 32 bits in JavaScript, where the upper half of a timestamp's range is negative *)
let unsigned n = if n < 0 then float_of_int n +. 4294967296. else float_of_int n

let rec to_json : t -> J.t = function
  | Null -> J.Null
  | Bool b -> J.Bool b
  | Int n -> J.Obj [ ((if is_int32 n then "$numberInt" else "$numberLong"), J.String (string_of_int n)) ]
  | Int64 n -> J.Obj [ ("$numberLong", J.String (Int64.to_string n)) ]
  | Float f -> J.Obj [ ("$numberDouble", J.String (double_string f)) ]
  | String s -> J.String s
  | Document kvs -> J.Obj (List.map (fun (k, v) -> (k, to_json v)) kvs)
  | Array xs -> J.List (List.map to_json xs)
  | Object_id s -> J.Obj [ ("$oid", J.String s) ]
  | Date ms -> J.Obj [ ("$date", J.Obj [ ("$numberLong", J.String (Int64.to_string ms)) ]) ]
  | Timestamp { t; i } ->
      J.Obj [ ("$timestamp", J.Obj [ ("t", J.Number (unsigned t)); ("i", J.Number (unsigned i)) ]) ]
  | Binary { subtype; data } ->
      J.Obj [ ("$binary", J.Obj [ ("base64", J.String (Base64.encode data)); ("subType", J.String (Printf.sprintf "%02x" subtype)) ]) ]
  | Regex { pattern; options } ->
      J.Obj [ ("$regularExpression", J.Obj [ ("pattern", J.String pattern); ("options", J.String (Codec.in_order options)) ]) ]
  | Decimal128 s -> J.Obj [ ("$numberDecimal", J.String s) ]
  | Code c -> J.Obj [ ("$code", J.String c) ]
  | Code_with_scope (c, kvs) ->
      J.Obj [ ("$code", J.String c); ("$scope", J.Obj (List.map (fun (k, v) -> (k, to_json v)) kvs)) ]
  | Symbol s -> J.Obj [ ("$symbol", J.String s) ]
  | Min_key -> J.Obj [ ("$minKey", J.Number 1.) ]
  | Max_key -> J.Obj [ ("$maxKey", J.Number 1.) ]

(* ---- extended-JSON AST -> Bson.t (canonical or relaxed) ------------------ *)

(* An object with one of these names is what the name says, and nothing else can be in it. *)
let names =
  [ "$oid"; "$date"; "$numberInt"; "$numberLong"; "$numberDouble"; "$numberDecimal"; "$binary"; "$uuid"; "$regularExpression"; "$timestamp"; "$code";
    "$symbol"; "$minKey"; "$maxKey"; "$undefined"; "$dbPointer" ]

let consists_of chars s = String.for_all (String.contains chars) s
let whole s = if consists_of "-0123456789" s then Int64.of_string_opt s else None

let double = function
  | "Infinity" -> Some Float.infinity
  | "-Infinity" -> Some Float.neg_infinity
  | "NaN" -> Some Float.nan
  | s -> if consists_of "+-.0123456789eE" s then float_of_string_opt s else None

let int32 f = if Float.is_integer f && f >= 0. && f < 4294967296. then Some (Int64.to_int (Int64.of_float f)) else None

let binary base64 kind =
  match (Base64.decode base64, if consists_of "0123456789abcdefABCDEF" kind then int_of_string_opt ("0x" ^ kind) else None) with
  | Some data, Some subtype when subtype < 256 -> Some (Binary { subtype; data })
  | _ -> None

let uuid s = match Notation.of_uuid s with data -> Some (Binary { subtype = 4; data }) | exception Notation.Unfit -> None
let regex pattern options = if String.contains (pattern ^ options) '\000' then None else Some (Regex { pattern; options = Codec.in_order options })

(* what an object says by these two names, in whatever order *)
let both a b = function
  | [ (x, v); (y, w) ] when x = a && y = b -> Some (v, w)
  | [ (y, w); (x, v) ] when x = a && y = b -> Some (v, w)
  | _ -> None

let of_number f =
  if Float.is_integer f && Float.abs f < J.int_cutoff then
    let n = Int64.of_float f in
    if Int64.equal (Int64.of_int (Int64.to_int n)) n then Int (Int64.to_int n) else Int64 n
  else Float f

let rec of_json : J.t -> t = function
  | J.Null -> Null
  | J.Bool b -> Bool b
  | J.Number f -> of_number f
  | J.String s -> String s
  | J.List xs -> Array (List.map of_json xs)
  | J.Obj fields -> (
    match List.find_opt (fun (name, _) -> String.starts_with ~prefix:"$" name && List.mem name names) fields with
    | Some (name, _) -> ( match meant fields with Some v -> v | None -> raise (J.Parse_error ("malformed " ^ name ^ " in extended JSON")))
    | None -> (
      (* as it was written before there was $regularExpression; in a selector it means the same *)
      match both "$regex" "$options" fields with
      | Some (String pattern, String options) -> Regex { pattern; options }
      | _ -> of_fields fields))

and of_fields fields =
  let field (name, v) = if String.contains name '\000' then raise (J.Parse_error "a name with a zero byte") else (name, of_json v) in
  Document (List.map field fields)

and meant : (string * J.t) list -> t option = function
  | [ ("$oid", String s) ] -> object_id_of_string s
  | [ ("$date", String s) ] -> Option.map (fun ms -> Date ms) (Date_text.read_iso s)
  | [ ("$date", Obj [ ("$numberLong", String s) ]) ] -> Option.map (fun ms -> Date ms) (whole s)
  (* as Meteor has it, and MongoDB's tools of long ago *)
  | [ ("$date", Number ms) ] when Float.abs ms < 9e18 -> Some (Date (Int64.of_float ms))
  | [ ("$numberInt", String s) ] -> (
    match whole s with Some n when Int64.equal n (Int64.of_int32 (Int64.to_int32 n)) -> Some (Int (Int64.to_int n)) | _ -> None)
  | [ ("$numberLong", String s) ] -> Option.map (fun n -> Int64 n) (whole s)
  | [ ("$numberDouble", String s) ] -> Option.map (fun f -> Float f) (double s)
  | [ ("$numberDecimal", String s) ] -> Option.map (fun d -> Decimal128 (Decimal.to_string d)) (Decimal.of_string ~exact:true s)
  | [ ("$binary", Obj d) ] -> ( match both "base64" "subType" d with Some (String data, String kind) -> binary data kind | _ -> None)
  | [ ("$uuid", String s) ] -> uuid s
  | [ ("$regularExpression", Obj d) ] -> ( match both "pattern" "options" d with Some (String pattern, String options) -> regex pattern options | _ -> None)
  | [ ("$timestamp", Obj d) ] -> (
    match both "t" "i" d with
    | Some (Number t, Number i) -> ( match (int32 t, int32 i) with Some t, Some i -> Some (Timestamp { t; i }) | _ -> None)
    | _ -> None)
  | [ ("$code", String s) ] -> Some (Code s)
  | [ ("$symbol", String s) ] -> Some (Symbol s)
  | [ ("$minKey", Number 1.) ] -> Some Min_key
  | [ ("$maxKey", Number 1.) ] -> Some Max_key
  | [ ("$undefined", Bool true) ] -> Some Null
  | [ ("$dbPointer", Obj d) ] -> ( match both "$ref" "$id" d with Some ((String _ as name), id) -> Some (of_fields [ ("$ref", name); ("$id", id) ]) | _ -> None)
  | d -> (
    match both "$code" "$scope" d with
    | Some (String s, (Obj _ as scope)) -> Some (Code_with_scope (s, fields (of_json scope)))
    | _ -> ( match both "$binary" "$type" d with Some (String data, String kind) -> binary data kind | _ -> None))

(* ---- Bson.t -> relaxed extended-JSON AST ---------------------------------
   What an HTTP API answers with: a number is JSON's, and a date can be read. What JSON's numbers cannot hold exactly, integers
   beyond 2^53 and what is not finite, stays canonical, and so does what has no form in JSON. *)

let float_exact n = Int64.of_float (Int64.to_float n) = n

(* the years that ISO 8601 writes with four digits, and fractions of a second only where there are some *)
let readable_date ms =
  if ms < 0L || ms >= 253_402_300_800_000L then None
  else
    let s = Date_text.iso ms in
    Some (if Int64.rem ms 1000L = 0L then String.sub s 0 19 ^ "Z" else s)

let rec to_relaxed_json : t -> J.t = function
  | Int n -> if float_exact (Int64.of_int n) then J.Number (float_of_int n) else to_json (Int n)
  | Int64 n -> if float_exact n then J.Number (Int64.to_float n) else to_json (Int64 n)
  | Float f -> if Float.is_finite f then J.Number f else to_json (Float f)
  | Date ms -> ( match readable_date ms with Some s -> J.Obj [ ("$date", J.String s) ] | None -> to_json (Date ms))
  | Code_with_scope (c, kvs) -> J.Obj [ ("$code", J.String c); ("$scope", to_relaxed_json (Document kvs)) ]
  | Document kvs -> J.Obj (List.map (fun (k, v) -> (k, to_relaxed_json v)) kvs)
  | Array xs -> J.List (List.map to_relaxed_json xs)
  | other -> to_json other

(* ---- text ----------------------------------------------------------------- *)

let to_string b = J.to_string (to_json b)
let to_relaxed_string b = J.to_string (to_relaxed_json b)
let of_string s = of_json (J.parse s)
let of_string_opt s = match of_string s with v -> Some v | exception J.Parse_error _ -> None
let list_of_string s = match J.parse s with J.List xs -> List.map of_json xs | other -> [ of_json other ]
