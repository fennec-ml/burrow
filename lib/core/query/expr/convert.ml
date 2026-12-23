open Refused
open Term
open Notation

type how = { base : int option; big_endian : bool; format : string option; subtype : unit -> int }

let plainly = { base = None; big_endian = false; format = None; subtype = (fun () -> 0) }

let text_of_bytes format subtype data =
  match format with
  | "base64" -> Base64.encode data
  | "base64url" -> base64_url data
  | "hex" -> hex data
  | "utf8" when String.is_valid_utf_8 data -> data
  | ("uuid" | "auto") when subtype = 4 && String.length data = 16 -> uuid data
  | "auto" -> Base64.encode data
  | _ -> unfit ()

let bytes_of_text format subtype s =
  if (format = "uuid") <> (subtype = 4) then unfit ();
  match format with
  | "base64" -> of_base64 s
  | "base64url" -> of_base64_url s
  | "hex" -> of_hex s
  | "utf8" when String.is_valid_utf_8 s -> s
  | "uuid" -> of_uuid s
  | _ -> unfit ()

let need_format how =
  match how.format with Some f -> f | None -> refuse 4341115 "a conversion between a string and binary data needs a 'format'"

(* ---- values as JSON, and back ----------------------------------------------------------------- *)

(* MongoDB also escapes the control characters from U+007F to U+009F. *)
let quoted s =
  let s = Json.(to_string (String s)) in
  let b = Buffer.create (String.length s) in
  let is_control i = s.[i] = '\127' || (s.[i] >= '\128' && s.[i] < '\160' && s.[i - 1] = '\194') in
  let add i c =
    if is_control i then Printf.bprintf b "\\u00%02x" (Char.code c)
    else if c <> '\194' || not (is_control (i + 1)) then Buffer.add_char b c
  in
  String.iteri add s;
  Buffer.contents b

let rec text how (v : Bson.t) =
  match (v, how.base) with
  | (Int _ | Int64 _ | Float _ | Decimal128 _), Some base -> text_of_whole base (or_unfit (Num.to_int64 v))
  | (String s | Symbol s | Code s | Object_id s | Decimal128 s), _ -> s
  | Int n, _ -> string_of_int n
  | Int64 n, _ -> Int64.to_string n
  | Float f, _ -> Num.float_to_string f
  | Bool b, _ -> string_of_bool b
  | Date ms, _ -> Date_text.iso ms
  | Timestamp { t; i }, _ -> Printf.sprintf "Timestamp(%Ld, %Ld)" (unsigned t) (unsigned i)
  | Regex { pattern; options }, _ -> Printf.sprintf "/%s/%s" pattern options
  | Binary { subtype; data }, _ -> text_of_bytes (need_format how) subtype (stored subtype data)
  | Code_with_scope (code, scope), _ -> Printf.sprintf "CodeWScope(%s, %s)" (quoted code) (Bson.to_string (Document scope))
  | (Document _ | Array _), _ -> json v
  | Null, _ -> "null"
  | Min_key, _ -> "MinKey"
  | Max_key, _ -> "MaxKey"

and json v =
  let b = Buffer.create 64 and steps = ref 0 in
  let add = Buffer.add_string b in
  let is_plain : Bson.t -> bool = function
    | Null | Bool _ -> true
    | Float f -> Float.is_finite f
    | Decimal128 _ as v -> ( match Bson.decimal v with Finite _ -> true | _ -> false)
    | v -> Num.is_whole v
  in
  let part i =
    incr steps;
    Pace.at !steps;
    check_text (Buffer.length b);
    if i > 0 then add ","
  in
  let rec go : Bson.t -> unit = function
    | Array l -> add "["; List.iteri (fun i v -> part i; go v) l; add "]"
    (* MongoDB does not look at what is in a name *)
    | Document d -> add "{"; List.iteri (fun i (name, v) -> part i; add "\""; add name; add "\":"; go v) d; add "}"
    | v -> add (if is_plain v then text plainly v else quoted (text { plainly with format = Some "auto" } v))
  in
  go v;
  Buffer.contents b

(* A number keeps its text, behind a byte that no string has in it: {!Json.Number} does not tell 1 from 1.0. *)
let number s = Json.String ("\255" ^ s)

let rec of_json : Json.t -> Bson.t = function
  | Null -> Null
  | Bool b -> Bool b
  | Number f -> Float f
  | String s when String.starts_with ~prefix:"\255" s -> (
    let s = String.sub s 1 (String.length s - 1) in
    match whole_of_text 10 s with
    | n -> Num.of_int64 n
    | exception Unfit -> ( match float_of_string s with f when Float.is_finite f -> Float f | _ -> unfit ()))
  | String s -> String s
  | List l -> Array (List.map of_json l)
  | Obj d -> Document (Latest.of_list (List.map (fun (name, v) -> if Text.has name '\000' then unfit () else (name, of_json v)) d))

let of_text s =
  let mark = "\u{feff}" in
  let s = if String.starts_with ~prefix:mark s then String.sub s 3 (String.length s - 3) else s in
  if not (String.is_valid_utf_8 s) then unfit ();
  match Json.parse ~number ~half:unfit s with j -> of_json j | exception Json.Parse_error _ -> unfit ()

(* ---- to each type ------------------------------------------------------------------------------ *)

let long_of_bytes how subtype data =
  let bytes = stored subtype data in
  if List.mem (String.length bytes) [ 1; 2; 4; 8 ] then Notation.long_of_bytes ~big_endian:how.big_endian bytes else unfit ()

let to_long how (v : Bson.t) =
  match v with
  | Int _ | Int64 _ -> Num.long v
  | Bool b -> if b then 1L else 0L
  | Float _ -> or_unfit (Num.to_long v)
  | Decimal128 _ -> or_unfit (Decimal.to_int64 (Bson.decimal v))
  | String s -> whole_of_text (Option.value ~default:10 how.base) s
  | Date ms -> ms
  | Binary { subtype; data } -> long_of_bytes how subtype data
  | _ -> unfit ()

(* a double is held against the limits before it loses its fraction, a decimal afterwards *)
let to_int how (v : Bson.t) =
  match v with
  | Date _ -> unfit ()
  | Float f when not (f >= -2147483648. && f <= 2147483647.) -> unfit ()
  | Binary { subtype; data } when String.length (stored subtype data) = 8 -> unfit ()
  | v -> ( match Num.of_int64 (to_long how v) with Int _ as n -> n | _ -> unfit ())

let to_double how (v : Bson.t) =
  match v with
  | Int _ | Int64 _ | Float _ -> Num.to_float v
  | Decimal128 _ -> nearest ~least:Float.min_float (Bson.decimal v) (Num.to_float v)
  | String s when how.base = None -> float_of_text s
  | String _ | Bool _ | Date _ -> Int64.to_float (to_long how v)
  | Binary { subtype; data } -> (
    let n = long_of_bytes how subtype data in
    match String.length (stored subtype data) with 4 -> Int32.float_of_bits (Int64.to_int32 n) | 8 -> Int64.float_of_bits n | _ -> unfit ())
  | _ -> unfit ()

let to_decimal how (v : Bson.t) =
  match v with
  | Decimal128 _ -> v
  | Int _ | Int64 _ | Float _ -> Num.of_decimal (Num.to_decimal v)
  | String s when how.base = None -> Num.of_decimal (or_unfit (Decimal.of_string s))
  | String _ | Bool _ | Date _ -> Num.of_decimal (Decimal.of_int64 (to_long how v))
  | _ -> unfit ()

let to_date (v : Bson.t) =
  match v with
  | Int64 _ | Float _ | Decimal128 _ -> to_long plainly v
  | String s -> or_unfit (Date_text.read Calendar.utc s)
  | v -> or_unfit (instant v)

let to_object_id (v : Bson.t) =
  match v with
  | Object_id _ -> v
  | String s -> or_unfit (Bson.object_id_of_string s)
  | _ -> unfit ()

let to_binary how (v : Bson.t) =
  let bytes size n = Bson.Binary { subtype = how.subtype (); data = bytes_of_long ~big_endian:how.big_endian size n } in
  match v with
  | Binary { subtype; _ } when subtype = how.subtype () -> v
  | Int n when Bson.is_int32 n -> bytes 4 (Int64.of_int n)
  | Int _ | Int64 _ -> bytes 8 (Num.long v)
  | Float f -> bytes 8 (Int64.bits_of_float f)
  | String s ->
    let format = need_format how in
    let subtype = how.subtype () in
    Binary { subtype; data = bytes_of_text format subtype s }
  | Array l ->
    let data = Vectors.of_list ~big_endian:how.big_endian l in
    (* MongoDB has no use for the subtype here, but refuses a wrong one beside a vector of floats *)
    if String.starts_with ~prefix:Vectors.floats data then ignore (how.subtype ());
    Binary { subtype = Vectors.subtype; data }
  | _ -> unfit ()

let to_array how (v : Bson.t) =
  match v with
  | String s -> ( match of_text s with Array _ as a -> a | _ -> unfit ())
  | Binary { subtype; data } when subtype = Vectors.subtype -> Array (Vectors.to_list ~big_endian:how.big_endian data)
  | _ -> unfit ()

let conversion name how (v : Bson.t) : Bson.t =
  match name with
  | "double" -> Float (to_double how v)
  | "string" -> String (text how v)
  | "object" -> ( match v with String s -> ( match of_text s with Document _ as d -> d | _ -> unfit ()) | _ -> unfit ())
  | "array" -> to_array how v
  | "binData" -> to_binary how v
  | "objectId" -> to_object_id v
  | "bool" -> Bool (truthy v)
  | "date" -> Date (to_date v)
  | "int" -> to_int how v
  | "long" -> Int64 (to_long how v)
  | "decimal" -> to_decimal how v
  | _ -> unfit ()

let refused v name = refuse 241 "%s, a value of type %s, cannot become a value of type %s" (Bson.brief v) (kind v) name

(* ---- the operators -------------------------------------------------------------------------------- *)

let to_type ?(how = plainly) name c =
  let convert v = if nothing v then Bson.Null else try conversion name how v with Unfit -> refused v name in
  match all c with [ a ] -> map c convert a | l -> refuse 50723 "%s requires a single argument, got %d" c.op (List.length l)

let target to_ =
  let v = match to_ with Bson.Document d -> Option.value ~default:missing (Bson.field "type" d) | v -> v in
  let wrong code = needs code "$convert" "the name or the number of a type as 'to'" v in
  let known code test = match List.find_opt test (("missing", 0) :: Schema.types) with Some (name, _) -> name | None -> wrong code in
  match (v, Num.to_int32 v) with
  | String name, _ -> known 2 (fun (n, _) -> n = name)
  | _, Some number -> known 9 (fun (_, n) -> n = number)
  | _, None -> wrong 9

(* one of the values that are allowed; [wrong] is the number if it is of another kind, and [unknown] if it is none of them *)
let choice ~wrong ~unknown name read allowed v =
  let refused code = needs code "$convert" (Printf.sprintf "another '%s'" name) v in
  if nothing v then None else match read v with Some x -> if List.mem x allowed then Some x else refused unknown | None -> refused wrong

let a_text = function Bson.String s -> Some s | _ -> None

let subtype = function
  | Bson.Document d -> (
    let known n = n >= 0 && n <= 9 || n = 128 || n = 255 in
    match Bson.field "subtype" d with
    | None -> 0
    | Some v -> (
      let wrong code = needs code "$convert" "another 'subtype'" v in
      match Num.to_int32 v with
      | Some n -> if known n then n else wrong 4341107
      | None -> wrong (if Num.is_number v then 4341106 else 4341108)))
  | _ -> 0

let convert c =
  let parts = named c ~not_object:9 ~unknown:9 [ "input"; "to"; "format"; "base"; "byteOrder"; "onError"; "onNull" ] in
  let input = need c 9 "input" parts and to_ = need c 9 "to" parts in
  let given name = part_or Null name parts in
  let base = given "base" and format = given "format" and order = given "byteOrder" and on_null = given "onNull" in
  combine c (List.map snd parts) (fun env ->
      let to_ = value env to_ in
      let v = value env input in
      let base = value env base in
      let format = value env format in
      let order = value env order in
      let name = if nothing to_ then None else Some (target to_) in
      match name with
      | _ when nothing v -> value env on_null
      | None -> Null
      | Some name -> (
        let base = choice ~wrong:3501300 ~unknown:3501301 "base" Num.to_int32 [ 2; 8; 10; 16 ] base in
        let format = choice ~wrong:4341114 ~unknown:4341125 "format" a_text [ "auto"; "base64"; "base64url"; "hex"; "utf8"; "uuid" ] format in
        let big_endian = choice ~wrong:9130001 ~unknown:9130002 "byteOrder" a_text [ "little"; "big" ] order = Some "big" in
        let how = { base; format; big_endian; subtype = (fun () -> subtype to_) } in
        try conversion name how v with Unfit -> ( match part "onError" parts with Some e -> value env e | None -> refused v name)))

let find : string -> (call -> t) option = function
  | "$convert" -> Some convert
  | "$toDouble" -> Some (to_type "double")
  | "$toString" -> Some (to_type ~how:{ plainly with format = Some "auto" } "string")
  | "$toObject" -> Some (to_type "object")
  | "$toArray" -> Some (to_type "array")
  | "$toUUID" -> Some (to_type ~how:{ plainly with format = Some "uuid"; subtype = (fun () -> 4) } "binData")
  | "$toObjectId" -> Some (to_type "objectId")
  | "$toBool" -> Some (to_type "bool")
  | "$toDate" -> Some (to_type "date")
  | "$toInt" -> Some (to_type "int")
  | "$toLong" -> Some (to_type "long")
  | "$toDecimal" -> Some (to_type "decimal")
  | _ -> None
