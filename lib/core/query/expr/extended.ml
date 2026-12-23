open Term
open Notation

(* What JSON has no words for is an object, whose name says what it is. *)
let said name v = Bson.Document [ (name, v) ]

(* the dates that MongoDB can write as text here: up to the year 3000 *)
let is_readable ms = ms >= 0L && ms < 32_535_215_999_000L

let rec written ~relaxed (v : Bson.t) : Bson.t =
  let text name s = said name (str s) in
  match v with
  | Null | Bool _ | String _ -> v
  | (Int _ | Int64 _) when relaxed -> v
  | Float f when relaxed && Float.is_finite f -> v
  | Int n when Bson.is_int32 n -> text "$numberInt" (string_of_int n)
  | Int _ | Int64 _ -> text "$numberLong" (Int64.to_string (Num.long v))
  | Float f -> text "$numberDouble" (Num.float_to_string f)
  | Decimal128 s -> text "$numberDecimal" s
  | Array l -> Array (List.map (written ~relaxed) l)
  | Document d -> Document (List.map (fun (name, v) -> (name, written ~relaxed v)) d)
  | Object_id s -> text "$oid" s
  | Date ms -> if relaxed && is_readable ms then text "$date" (Date_text.iso ms) else said "$date" (text "$numberLong" (Int64.to_string ms))
  | Timestamp { t; i } -> said "$timestamp" (Document [ ("t", Int64 (unsigned t)); ("i", Int64 (unsigned i)) ])
  | Binary { subtype = 4; data } when String.length data = 16 -> text "$uuid" (uuid data)
  | Binary { subtype; data } ->
    said "$binary" (Document [ ("base64", str (Base64.encode (stored subtype data))); ("subType", str (Printf.sprintf "%x" subtype)) ])
  | Regex { pattern; options } -> said "$regularExpression" (Document [ ("pattern", str pattern); ("options", str options) ])
  | Code s -> text "$code" s
  | Code_with_scope (s, scope) -> Document [ ("$code", str s); ("$scope", written ~relaxed:false (Document scope)) ]
  | Symbol s -> text "$symbol" s
  | Min_key -> said "$minKey" (int 1)
  | Max_key -> said "$maxKey" (int 1)

(* ---- and back ------------------------------------------------------------------------------- *)

(* [12], [-0x1f] or [017], as C has them *)
let whole s =
  let n = String.length s in
  let first = if n > 0 && (s.[0] = '-' || s.[0] = '+') then 1 else 0 in
  let is i c = i < n && Char.lowercase_ascii s.[i] = c in
  if is first '0' && is (first + 1) 'x' then whole_of_text 16 ((if first = 0 then "+" else String.sub s 0 1) ^ String.sub s (first + 2) (n - first - 2))
  else whole_of_text (if is first '0' then 8 else 10) s

(* what is no number has one name *)
let number s =
  match Decimal.of_string s with
  | Some (Finite _ as d) -> d
  | Some d when Decimal.to_string d = s -> d
  | _ -> unfit ()

(* [2026-03-04T05:06Z] or [2026-03-04T05:06:07.089+01:00], and none before 1970 *)
let date s =
  let shape = String.map (function '0' .. '9' -> '0' | '-' -> '+' | c -> c) s in
  let is_one seconds = List.exists (fun zone -> shape = "0000+00+00T00:00" ^ seconds ^ zone) [ "Z"; "+0000"; "+00:00" ] in
  match Date_text.read Calendar.utc s with
  | Some ms when ms >= 0L && List.exists is_one [ ""; ":00"; ":00.0"; ":00.00"; ":00.000" ] -> ms
  | _ -> unfit ()

let binary data kind =
  let data = of_base64 data in
  match of_hex (if String.length kind = 1 then "0" ^ kind else kind) with
  | "\002" ->
    let own = String.sub data (min 4 (String.length data)) (max 0 (String.length data - 4)) in
    if stored 2 own = data then Bson.Binary { subtype = 2; data = own } else unfit ()
  | subtype -> if String.length subtype = 1 then Binary { subtype = Char.code subtype.[0]; data } else unfit ()

(* what the document says by these two names, in whatever order *)
let both a b d =
  match (List.assoc_opt a d, List.assoc_opt b d) with
  | Some v, Some w when List.compare_length_with d 2 = 0 -> (v, w)
  | _ -> unfit ()

(* the lower 32 bits *)
let half v = if Num.is_whole v then Int64.to_int (Int64.logand (Num.long v) 0xffffffffL) else unfit ()

let names =
  [ "$numberInt"; "$numberLong"; "$numberDouble"; "$numberDecimal"; "$oid"; "$date"; "$binary"; "$uuid"; "$regularExpression"; "$timestamp"; "$minKey";
    "$maxKey"; "$code"; "$scope"; "$symbol"; "$undefined"; "$dbPointer"; "$ref"; "$id" ]

(* A document with one of these names is what it says, and nothing else can be in it. A reference is refused, for MongoDB does that too. *)
let rec read (v : Bson.t) : Bson.t =
  match v with
  | Null | Bool _ | Int _ | Int64 _ | Float _ | String _ -> v
  | Array l -> Array (List.map read l)
  | Document d when List.exists (fun (name, _) -> List.mem name names) d -> meant d
  | Document d -> Document (Objects.last_of_each (List.map (fun (name, v) -> (name, read v)) d))
  | _ -> unfit ()

and meant : (string * Bson.t) list -> Bson.t = function
  | [ ("$numberInt", String s) ] -> ( match Num.of_int64 (whole s) with Int _ as n -> n | _ -> unfit ())
  | [ ("$numberLong", String s) ] -> Int64 (whole s)
  | [ ("$numberDouble", String s) ] -> let d = number s in Float (nearest ~least:(Float.succ 0.) d (float_of_string s))
  | [ ("$numberDecimal", String s) ] -> Num.of_decimal (number s)
  | [ ("$oid", String s) ] when Bson.object_id_of_string s <> None -> Object_id (String.lowercase_ascii s)
  | [ ("$date", String s) ] -> Date (date s)
  | [ ("$date", Document [ ("$numberLong", String s) ]) ] -> Date (whole s)
  | [ ("$binary", Document d) ] -> ( match both "base64" "subType" d with String data, String kind -> binary data kind | _ -> unfit ())
  | [ ("$uuid", String s) ] -> Binary { subtype = 4; data = of_uuid s }
  | [ ("$regularExpression", Document d) ] -> (
    match both "pattern" "options" d with String pattern, String options -> Regex { pattern; options } | _ -> unfit ())
  | [ ("$timestamp", Document d) ] -> let t, i = both "t" "i" d in Timestamp { t = half t; i = half i }
  | [ ("$minKey", Int 1) ] -> Min_key
  | [ ("$maxKey", Int 1) ] -> Max_key
  | [ ("$code", String s) ] -> Code s
  | [ ("$symbol", String s) ] -> Symbol s
  | [ ("$undefined", Bool true) ] -> Null
  | d -> ( match both "$code" "$scope" d with String s, (Document _ as scope) -> Code_with_scope (s, Bson.fields (read scope)) | _ -> unfit ())

(* ---- the operators ------------------------------------------------------------------------------ *)

let serialize c =
  let parts = named c ~not_object:9 ~unknown:9 [ "input"; "relaxed"; "onError" ] in
  let input = need c 9 "input" parts and relaxed = part_or (Bool true) "relaxed" parts in
  combine c [ input; relaxed ] (fun env ->
      let v = or_null (value env input) in
      match value env relaxed with Bool relaxed -> written ~relaxed v | v -> needs 2 c.op "a bool as 'relaxed'" v)

let deserialize c =
  let parts = named c ~not_object:9 ~unknown:9 [ "input"; "onError" ] in
  let input = need c 9 "input" parts in
  combine c (List.map snd parts) (fun env ->
      let v = or_null (value env input) in
      try read v with Unfit -> ( match part "onError" parts with Some e -> value env e | None -> needs 241 c.op "extended JSON" v))

let find : string -> (call -> t) option = function
  | "$serializeEJSON" -> Some serialize
  | "$deserializeEJSON" -> Some deserialize
  | _ -> None
