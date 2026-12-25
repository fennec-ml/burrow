(* It reads the notation into the extended JSON that means the same, [ObjectId('…')] into [{"$oid": "…"}], and {!Ejson} makes the values
   and refuses the wrong ones. *)

type reader = { text : string; mutable at : int; mutable depth : int }

let refuse r why =
  let before = String.sub r.text 0 (min r.at (String.length r.text)) in
  let line = List.length (String.split_on_char '\n' before) in
  let column = String.length before - (match String.rindex_opt before '\n' with Some i -> i | None -> -1) in
  raise (Json.Parse_error (Printf.sprintf "%s, at line %d, column %d" why line column))

let ends r = r.at >= String.length r.text
let fail r expected = refuse r (Printf.sprintf "%s, not %s" expected (if ends r then "the end" else Printf.sprintf "%C" r.text.[r.at]))
let peek r = if ends r then '\000' else r.text.[r.at]
let next r = r.at <- r.at + 1
let starts r s = String.length r.text - r.at >= String.length s && String.sub r.text r.at (String.length s) = s

let rec space r =
  match peek r with
  | ' ' | '\t' | '\n' | '\r' -> next r; space r
  | '/' when starts r "//" -> while not (ends r || peek r = '\n') do next r done; space r
  | '/' when starts r "/*" ->
    while not (ends r || starts r "*/") do next r done;
    if ends r then refuse r "a comment without an end";
    r.at <- r.at + 2;
    space r
  | _ -> ()

let taken r c = space r; peek r = c && (next r; true)
let expect r c = if not (taken r c) then fail r (Printf.sprintf "expected %c" c)

let while_ r holds =
  let from = r.at in
  while (not (ends r)) && holds (peek r) do next r done;
  String.sub r.text from (r.at - from)

let hex r digits =
  let s = String.sub r.text r.at (min digits (String.length r.text - r.at)) in
  match if String.length s = digits && not (String.contains s '_') then int_of_string_opt ("0x" ^ s) else None with
  | Some n -> r.at <- r.at + digits; n
  | None -> fail r (Printf.sprintf "expected %d hexadecimal digits" digits)

let quoted r =
  let quote = peek r and b = Buffer.create 16 in
  next r;
  let unicode () =
    let first = hex r 4 in
    let code =
      if first land 0xFC00 = 0xD800 && starts r "\\u" then begin
        r.at <- r.at + 2;
        0x10000 + ((first land 0x3FF) lsl 10) + (hex r 4 land 0x3FF)
      end
      else first
    in
    Buffer.add_utf_8_uchar b (if Uchar.is_valid code then Uchar.of_int code else Uchar.rep)
  in
  let rec go () =
    if ends r || peek r = '\n' then fail r (Printf.sprintf "expected the closing %c" quote);
    let c = peek r in
    next r;
    if c = '\\' then begin
      if ends r then fail r "expected what is escaped";
      let e = peek r in
      next r;
      (match e with
       | 'n' -> Buffer.add_char b '\n'
       | 't' -> Buffer.add_char b '\t'
       | 'r' -> Buffer.add_char b '\r'
       | 'b' -> Buffer.add_char b '\b'
       | 'f' -> Buffer.add_char b '\012'
       | 'x' -> Buffer.add_utf_8_uchar b (Uchar.of_int (hex r 2))
       | 'u' -> unicode ()
       | other -> Buffer.add_char b other);
      go ()
    end
    else if c <> quote then (Buffer.add_char b c; go ())
  in
  go ();
  Buffer.contents b

(* between slashes; one in brackets does not end it *)
let regex r =
  next r;
  let from = r.at in
  let rec go inside =
    match peek r with
    | '/' when not inside -> ()
    | '\\' -> next r; next r; go inside
    | c when ends r || c = '\n' -> fail r "expected the closing /"
    | '[' -> next r; go true
    | ']' -> next r; go false
    | _ -> next r; go inside
  in
  go false;
  let pattern = String.sub r.text from (r.at - from) in
  next r;
  Json.Obj [ ("$regularExpression", Obj [ ("pattern", String pattern); ("options", String (while_ r (function 'a' .. 'z' -> true | _ -> false))) ]) ]

let letter = function 'a' .. 'z' | 'A' .. 'Z' | '_' | '$' | '\128' .. '\255' -> true | _ -> false
let word r = while_ r (function '0' .. '9' -> true | c -> letter c)
let digits r = while_ r (function '0' .. '9' | 'a' .. 'z' | 'A' .. 'Z' | '.' | '+' | '-' -> true | _ -> false)

let number r =
  let from = r.at in
  let s = digits r in
  match if String.contains s '_' then None else float_of_string_opt s with
  | Some f when Float.is_finite f -> Json.Number f
  | _ when s = "-Infinity" -> Obj [ ("$numberDouble", String s) ]
  | _ -> r.at <- from; fail r "expected a number"

let rec value r : Json.t =
  space r;
  match peek r with
  | '{' -> deeper r (fun () -> Json.Obj (items r '}' (fun () -> let name = name r in expect r ':'; (name, value r))))
  | '[' -> deeper r (fun () -> Json.List (items r ']' (fun () -> value r)))
  | '"' | '\'' -> String (quoted r)
  | '/' -> regex r
  | '0' .. '9' | '-' | '.' -> number r
  | c when letter c -> let from = r.at in called r from (word r)
  | _ -> fail r "expected a value"

and deeper r f =
  if r.depth > 180 then refuse r "nested too deeply";
  next r;
  r.depth <- r.depth + 1;
  let v = f () in
  r.depth <- r.depth - 1;
  v

(* with commas between them, and one after the last if you like *)
and items : 'a. reader -> char -> (unit -> 'a) -> 'a list =
 fun r close item ->
  let rec go found =
    if taken r close then List.rev found
    else
      let found = item () :: found in
      if taken r ',' then go found
      else if taken r close then List.rev found
      else fail r (Printf.sprintf "expected , or %c" close)
  in
  go []

and name r =
  space r;
  match peek r with
  | '"' | '\'' -> quoted r
  | '0' .. '9' -> while_ r (function '0' .. '9' -> true | _ -> false)
  | c when letter c -> word r
  | _ -> fail r "expected a name"

and called r from w : Json.t =
  let arguments () = if taken r '(' then items r ')' (fun () -> value r) else [] in
  let wrong () = r.at <- from; refuse r (w ^ " has other arguments") in
  let text = function Json.String s -> s | Number f -> Json.to_string (Number f) | _ -> wrong () in
  let one name = match arguments () with [ v ] -> Json.Obj [ (name, String (text v)) ] | _ -> wrong () in
  match w with
  | "true" -> Bool true
  | "false" -> Bool false
  | "null" | "undefined" -> Null
  | "NaN" | "Infinity" -> Obj [ ("$numberDouble", String w) ]
  | "new" -> space r; let from = r.at in called r from (word r)
  | "ObjectId" -> one "$oid"
  | "UUID" -> one "$uuid"
  | "NumberInt" | "Int32" -> one "$numberInt"
  | "NumberLong" | "Long" -> one "$numberLong"
  | "NumberDecimal" | "Decimal128" -> one "$numberDecimal"
  | "Double" -> one "$numberDouble"
  | "ISODate" | "Date" -> ( match arguments () with [ ((String _ | Number _) as at) ] -> Obj [ ("$date", at) ] | _ -> wrong ())
  | "Timestamp" -> (
    match arguments () with
    | [ (Number _ as t); (Number _ as i) ] -> Obj [ ("$timestamp", Obj [ ("t", t); ("i", i) ]) ]
    | [ Obj [ ("t", t); ("i", i) ] ] -> Obj [ ("$timestamp", Obj [ ("t", t); ("i", i) ]) ]
    | _ -> wrong ())
  | "BinData" -> (
    match arguments () with
    | [ Number kind; String data ] when Float.is_integer kind && kind >= 0. && kind < 256. ->
      Obj [ ("$binary", Obj [ ("base64", String data); ("subType", String (Printf.sprintf "%02x" (int_of_float kind))) ]) ]
    | _ -> wrong ())
  | "MinKey" -> ignore (arguments ()); Obj [ ("$minKey", Number 1.) ]
  | "MaxKey" -> ignore (arguments ()); Obj [ ("$maxKey", Number 1.) ]
  | _ -> r.at <- from; refuse r (w ^ " is no value, and a text has quotes")

let read text =
  let r = { text; at = 0; depth = 0 } in
  let v = value r in
  space r;
  if not (ends r) then fail r "expected nothing more";
  v

let doc text = match read text with Obj _ as d -> Ejson.of_json d | _ -> fail { text; at = 0; depth = 0 } "expected a document"
let docs text = match read text with List l -> List.map Ejson.of_json l | v -> [ Ejson.of_json v ]
let pp fmt v = Format.pp_print_string fmt (Bson.to_string v)
