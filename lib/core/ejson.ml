(* MongoDB's extended JSON, as its specification has it. In the canonical form every number is a string with its type
   ($numberInt, $numberLong, $numberDouble), so that nothing is lost whatever reads it. Both forms are read, and what is in
   neither is a plain document. *)

module J = Json
open Bson

(* 5.0 is no int *)
let double_string f =
  let s = Num.float_to_string f in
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
      J.Obj [ ("$regularExpression", J.Obj [ ("pattern", J.String pattern); ("options", J.String options) ]) ]
  | Decimal128 s -> J.Obj [ ("$numberDecimal", J.String s) ]
  | Code c -> J.Obj [ ("$code", J.String c) ]
  | Code_with_scope (c, kvs) ->
      J.Obj [ ("$code", J.String c); ("$scope", J.Obj (List.map (fun (k, v) -> (k, to_json v)) kvs)) ]
  | Symbol s -> J.Obj [ ("$symbol", J.String s) ]
  | Min_key -> J.Obj [ ("$minKey", J.Number 1.) ]
  | Max_key -> J.Obj [ ("$maxKey", J.Number 1.) ]

(* ---- extended-JSON AST -> Bson.t (canonical or relaxed) ------------------ *)

let int64_of_json = function
  | J.String s -> ( match Int64.of_string_opt s with Some n -> n | None -> 0L)
  | J.Number f -> Int64.of_float f
  | _ -> 0L

let int_of_json = function
  | J.String s -> ( match int_of_string_opt s with Some n -> n | None -> 0)
  | J.Number f -> int_of_float f
  | _ -> 0

let float_of_ejson_string = function
  | "Infinity" -> Float.infinity
  | "-Infinity" -> Float.neg_infinity
  | "NaN" -> Float.nan
  | s -> ( match float_of_string_opt s with Some f -> f | None -> 0.)

let float_of_json = function
  | J.String s -> float_of_ejson_string s
  | J.Number f -> f
  | _ -> 0.

let whole f =
  let n = Int64.of_float f in
  if Int64.equal (Int64.of_int (Int64.to_int n)) n then Int (Int64.to_int n) else Int64 n

let binary base64 subtype =
  Binary
    { data = Option.value ~default:"" (Base64.decode base64);
      subtype = Option.value ~default:0 (int_of_string_opt ("0x" ^ subtype)) }

let rec of_json : J.t -> t = function
  | J.Null -> Null
  | J.Bool b -> Bool b
  | J.Number f -> if Float.is_integer f && Float.abs f < J.int_cutoff then whole f else Float f
  | J.String s -> String s
  | J.List xs -> Array (List.map of_json xs)
  | J.Obj kvs -> of_assoc kvs

and of_assoc kvs =
  match kvs with
  | [ ("$oid", J.String s) ] -> Object_id s
  | [ ("$date", J.Obj [ ("$numberLong", n) ]) ] -> Date (int64_of_json n)
  | [ ("$date", J.Number ms) ] -> Date (Int64.of_float ms)
  | [ ("$date", J.String s) ] when Option.is_some (Date_text.read Calendar.utc s) -> Date (Option.get (Date_text.read Calendar.utc s))
  | [ ("$numberLong", n) ] -> Int64 (int64_of_json n)
  | [ ("$numberInt", n) ] -> Int (int_of_json n)
  | [ ("$numberDouble", n) ] -> Float (float_of_json n)
  | [ ("$numberDecimal", J.String s) ] -> Decimal128 (Option.fold ~none:s ~some:Decimal.to_string (Decimal.of_string s))
  | [ ("$symbol", J.String s) ] -> Symbol s
  | [ ("$timestamp", J.Obj ts) ] ->
      let g k = match List.assoc_opt k ts with Some v -> int_of_json v | None -> 0 in
      Timestamp { t = g "t"; i = g "i" }
  | [ ("$minKey", _) ] -> Min_key
  | [ ("$maxKey", _) ] -> Max_key
  | [ ("$binary", J.Obj b) ] ->
      let g k = match List.assoc_opt k b with Some (J.String s) -> s | _ -> "" in
      binary (g "base64") (g "subType")
  | [ ("$binary", J.String data); ("$type", J.String st) ] -> binary data st
  | [ ("$regularExpression", J.Obj r) ] ->
      let g k = match List.assoc_opt k r with Some (J.String s) -> s | _ -> "" in
      Regex { pattern = g "pattern"; options = g "options" }
  | [ ("$regex", J.String p); ("$options", J.String o) ] -> Regex { pattern = p; options = o }
  | [ ("$code", J.String c) ] -> Code c
  | [ ("$code", J.String c); ("$scope", J.Obj s) ] ->
      Code_with_scope (c, List.map (fun (k, v) -> (k, of_json v)) s)
  | _ -> Document (List.map (fun (k, v) -> (k, of_json v)) kvs)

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
let of_string_opt s = match J.parse_opt s with Some j -> Some (of_json j) | None -> None
let list_of_string s = match J.parse s with J.List xs -> List.map of_json xs | other -> [ of_json other ]
