open Js

let refuse text = Refused.refuse 2 text

(* ---- from JavaScript ------------------------------------------------------------------ *)

let classes = obj [||]

(* The class of the first instance that is not one of ours is the one the program works with. *)
let learn name v =
  let known = get classes (text name) in
  if to_bool (get known (text "ours")) then set classes (text name) (get v (text "constructor"))

let low_bits bigint = meth (expr "BigInt") "asIntN" [| int 64; bigint |]
let int64 bigint = Int64.of_string (to_text (meth bigint "toString" [||]))

let long_of_bigint v =
  if not (same (low_bits v) v) then refuse "a bigint has to fit in 64 bits";
  int64 v

(* A Long and a Timestamp are kept differently by each version of [bson], but as text they are the same number in all. *)
let long_of_text v = int64 (low_bits (call (expr "BigInt") [| meth v "toString" [||] |]))

let number v : Bson.t =
  let n = to_int v in
  (* -0 is a double *)
  if same (int n) v && (n <> 0 || 1. /. to_float v > 0.) then Int n else Float (to_float v)

external pattern : Js.t -> Js.t = "burrow_pattern"

let regex v : Bson.t =
  let known c = String.contains "ims" c in
  Regex { pattern = to_text (pattern v); options = String.of_seq (Seq.filter known (String.to_seq (to_text (get v (text "flags"))))) }

let binary v subtype : Bson.t = Binary { subtype; data = to_bytes v }

let object_id v =
  match Bson.object_id_of_string (to_text (meth v "toHexString" [||])) with
  | Some id -> learn "ObjectId" v; id
  | None -> refuse "an ObjectId has 24 hexadecimal digits"

let date v : Bson.t =
  let ms = to_float (meth v "getTime" [||]) in
  if Float.is_nan ms then refuse "an invalid Date";
  Date (Int64.of_float ms)

let decimal v : Bson.t =
  match Decimal.of_string (to_text (meth v "toString" [||])) with
  | Some d -> learn "Decimal128" v; Decimal128 (Decimal.to_string d)
  | None -> refuse "this Decimal128 is no number"

(* What an instance of a class stands for. [read] is for what is in it, and [fields] if it is only an object with fields. *)
let instance ~read ~fields v : Bson.t =
  let its name = get v (text name) in
  let code () = to_text (meth (its "code") "toString" [||]) in
  match if is (its "_bsontype") "string" then to_text (its "_bsontype") else "" with
  | "ObjectId" | "ObjectID" -> object_id v
  | "Decimal128" -> decimal v
  | "Long" -> Int64 (long_of_text v)
  | "Int32" -> Int (to_int (its "value"))
  | "Double" -> Float (to_float (its "value"))
  | "Timestamp" ->
    learn "Timestamp" v;
    let both = long_of_text v in
    Timestamp { t = Int64.to_int (Int64.shift_right both 32); i = Int64.to_int both }
  | "Binary" ->
    learn "Binary" v;
    let used = its "position" in
    binary (meth (its "buffer") "subarray" [| int 0; used |]) (to_int (its "sub_type"))
  | "UUID" -> binary (its "id") 4
  | "Code" ->
    learn "Code" v;
    if nothing (its "scope") then Code (code ()) else Code_with_scope (code (), fields (its "scope"))
  | "BSONRegExp" -> learn "BSONRegExp" v; Regex { pattern = to_text (its "pattern"); options = to_text (its "options") }
  | "BSONSymbol" | "Symbol" -> Symbol (to_text (its "value"))
  | "MinKey" -> learn "MinKey" v; Min_key
  | "MaxKey" -> learn "MaxKey" v; Max_key
  | "DBRef" -> read (obj (Array.append [| ("$ref", its "collection"); ("$id", its "oid") |] (if nothing (its "db") then [||] else [| ("$db", its "db") |])))
  | _ when is (its "toHexString") "function" -> object_id v (* Meteor's *)
  | _ when is (its "toBSON") "function" -> read (meth v "toBSON" [||])
  | _ -> (
    (* the name holds for what comes from another window too *)
    match to_text (meth (expr "Object.prototype.toString") "call" [| v |]) with
    | "[object Date]" -> date v
    | "[object RegExp]" -> regex v
    | "[object Uint8Array]" -> binary v 0
    | "[object ArrayBuffer]" -> binary (make (expr "Uint8Array") [| v |]) 0
    | "[object String]" | "[object Number]" | "[object Boolean]" -> read (meth v "valueOf" [||])
    | "[object Map]" -> read (meth (expr "Object") "fromEntries" [| v |])
    | _ when is (get v (expr "Symbol.iterator")) "function" -> read (meth (expr "Array") "from" [| v |])
    | _ -> Document (fields v))

let deepest = 180
let absent v = match type_of v with "undefined" | "function" | "symbol" -> true | _ -> false

(* [absent_too] keeps the fields without a value, as null *)
let rec read ~absent_too depth v : Bson.t =
  match type_of v with
  | "string" -> String (to_text v)
  | "number" -> number v
  | "boolean" -> Bool (to_bool v)
  | "object" when not (same v null) ->
    if depth > deepest then Refused.refuse 15 "a document can have %d levels, and what contains itself has no end" deepest;
    if is_array v then Array (elements ~absent_too depth v (length v - 1) [])
    else if is_plain v then Document (fields ~absent_too depth v)
    else if is_a v (expr "Date") then date v
    else instance ~read:(read ~absent_too (depth + 1)) ~fields:(fields ~absent_too depth) v
  | "bigint" -> Int64 (long_of_bigint v)
  | _ -> Null

and elements ~absent_too depth v i rest =
  if i < 0 then rest else elements ~absent_too depth v (i - 1) (read ~absent_too (depth + 1) (item v i) :: rest)

and fields ~absent_too depth v =
  let names = keys v in
  named ~absent_too depth v names (length names - 1) []

and named ~absent_too depth v names i rest =
  if i < 0 then rest
  else
    let name = item names i in
    let x = get v name in
    let rest = if absent x && not absent_too then rest else (to_text name, read ~absent_too (depth + 1) x) :: rest in
    named ~absent_too depth v names (i - 1) rest

let of_js v = read ~absent_too:false 1 v
let a_document = function Bson.Document _ as d -> d | v -> Refused.refuse 14 "a document has to be an object, not %s" (Bson.to_string v)
let document v = a_document (of_js v)

let by_id id : Bson.t = Document [ ("_id", id) ]
let selects_nothing : Bson.t = Document [ ("$nor", Array [ Document [] ]) ]

let selector v : Bson.t =
  if is v "function" then Refused.refuse 14 "a selector is an object or an _id, not a function";
  match read ~absent_too:true 1 v with
  | Document _ as d -> d
  | Null -> selects_nothing
  | (String _ | Int _ | Int64 _ | Float _ | Object_id _ | Binary _) as id -> by_id id
  | v -> Refused.refuse 14 "a selector is an object or an _id, not %s" (Bson.to_string v)

(* a {!Query.Path.tree}, with a Map of the names, for JavaScript has its own *)
type wanted = Whole | Only of field list * t
and field = { name : string; its : t; wanted : wanted }

let wanted paths =
  let rec go : Query.Path.tree -> wanted = function
    | All -> Whole
    | tree -> let names = names tree in Only (names, make (expr "Map") [| of_list (List.map (fun f -> array [| f.its; any f |]) names) |])
  and names = function Part { name; inside; others } -> { name; its = text name; wanted = go inside } :: names others | Nothing | All -> [] in
  match paths with None -> Whole | Some paths -> go (Query.Path.tree paths)

(* An element of an array that has no fields only counts. *)
let rec part_of ~in_order wanted depth v : Bson.t =
  match wanted with
  | Only (names, by_name) when is v "object" && (not (same v null)) && depth <= deepest && (is_array v || is_plain v) ->
    if is_array v then
      Array (List.init (length v) (fun i -> match item v i with x when is x "object" -> part_of ~in_order wanted (depth + 1) x | _ -> Bson.Null))
    else if in_order && List.compare_length_with names 1 > 0 then let keys = keys v in Document (those by_name depth v keys (length keys - 1) [])
    else
      let one f rest = if to_bool (meth (expr "Object") "hasOwn" [| v; f.its |]) then with_field ~in_order f depth v rest else rest in
      Document (List.fold_right one names [])
  | _ -> read ~absent_too:false depth v

and those by_name depth v keys i rest =
  if i < 0 then rest
  else
    let f = meth by_name "get" [| item keys i |] in
    those by_name depth v keys (i - 1) (if same f undefined then rest else with_field ~in_order:true (own f) depth v rest)

and with_field ~in_order f depth v rest =
  let x = get v f.its in
  if absent x then rest else (f.name, part_of ~in_order f.wanted (depth + 1) x) :: rest

let part ?(in_order = false) paths = let wanted = wanted paths in fun v -> a_document (part_of ~in_order wanted 1 v)

(* ---- to JavaScript ------------------------------------------------------------------------ *)

let instance_of name args = make (get classes (text name)) args

let long ~big n =
  let f = Js.float (Int64.to_float n) in
  if (not big) && to_bool (meth (expr "Number") "isSafeInteger" [| f |]) then f
  else call (expr "BigInt") [| text (Int64.to_string n) |]

(* JavaScript knows only some of the options, and refuses a few patterns *)
let regexp pattern options =
  match if String.for_all (String.contains "ims") options then make (expr "RegExp") [| text pattern; text options |] else null with
  | r when not (same r null) -> r
  | _ | (exception _) -> instance_of "BSONRegExp" [| text pattern; text options |]

(* o.__proto__ = v would not make a field *)
let put o name v =
  if String.equal name "__proto__" then
    ignore (meth (expr "Object") "defineProperty" [| o; text name; obj [| ("value", v); ("enumerable", bool true); ("configurable", bool true); ("writable", bool true) |] |])
  else set o (text name) v

let unsigned n = Js.float (if n < 0 then float_of_int n +. 4294967296. else float_of_int n)

let object_of f fields =
  let o = obj [||] in
  List.iter (fun (name, v) -> put o name (f v)) fields;
  o

let rec to_js ~big (v : Bson.t) =
  match v with
  | String s | Symbol s -> text s
  | Int n -> int n
  | Float f -> Js.float f
  | Bool b -> bool b
  | Null -> null
  | Document fields -> let o = obj [||] in put_all ~big o fields; o
  | Array l -> let a = Js.array [||] in push_all ~big a l; a
  | Date ms -> make (expr "Date") [| Js.float (Int64.to_float ms) |]
  | Object_id hex -> instance_of "ObjectId" [| text hex |]
  | Int64 n -> long ~big n
  | Decimal128 s -> instance_of "Decimal128" [| text s |]
  | Binary { subtype = 0; data } -> bytes data
  | Binary { subtype; data } -> instance_of "Binary" [| bytes data; int subtype |]
  | Regex { pattern; options } -> regexp pattern options
  | Timestamp { t; i } -> instance_of "Timestamp" [| obj [| ("t", unsigned t); ("i", unsigned i) |] |]
  | Code c -> instance_of "Code" [| text c |]
  | Code_with_scope (c, scope) -> instance_of "Code" [| text c; to_js ~big (Document scope) |]
  | Min_key -> instance_of "MinKey" [||]
  | Max_key -> instance_of "MaxKey" [||]

(* loops of their own: most of the time that a query takes is spent in here *)
and put_all ~big o = function
  | [] -> ()
  | (name, v) :: rest -> put o name (to_js ~big v); put_all ~big o rest

and push_all ~big a = function
  | [] -> ()
  | v :: rest -> push a (to_js ~big v); push_all ~big a rest
