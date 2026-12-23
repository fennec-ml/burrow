(* the fewest digits that are read as the same number *)
let float f =
  if Float.is_nan f then "nan"
  else if Float.is_integer f && Float.abs f < 1e15 then Printf.sprintf "%.1f" f
  else
    let exact digits = let s = Printf.sprintf "%.*g" digits f in if float_of_string s = f then Some s else None in
    Option.get (List.find_map exact [ 15; 16; 17 ])

let hex data = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq data)))

let sort_key data = "CollationKey(0x" ^ hex data ^ ")"

let uuid data =
  let hex = hex data in
  String.concat "-" (List.map (fun (from, n) -> String.sub hex from n) [ (0, 8); (8, 4); (12, 4); (16, 4); (20, 12) ])

let rec value : Bson.t -> string = function
  | Null -> "null"
  | Bool b -> string_of_bool b
  | Int n -> string_of_int n
  | Int64 n -> Int64.to_string n
  | Float f -> float f
  | Decimal128 s -> s
  | String s | Symbol s -> "\"" ^ s ^ "\""
  | Object_id s -> "ObjectId('" ^ s ^ "')"
  | Date d -> Printf.sprintf "new Date(%Ld)" d
  | Timestamp { t; i } -> Printf.sprintf "Timestamp(%d, %d)" t i
  | Binary { subtype = 4; data } when String.length data = 16 -> Printf.sprintf "UUID(\"%s\")" (uuid data)
  | Binary { subtype; data } -> Printf.sprintf "BinData(%d, %s)" subtype (String.uppercase_ascii (hex data))
  | Regex { pattern; options } -> "/" ^ pattern ^ "/" ^ options
  | Code s -> s
  | Code_with_scope (s, scope) -> Printf.sprintf "CodeWScope( %s, %s)" s (value (Document scope))
  | Min_key -> "MinKey"
  | Max_key -> "MaxKey"
  | Document [] -> "{}"
  | Array [] -> "[]"
  | Document fields -> "{ " ^ String.concat ", " (List.map (fun (name, v) -> name ^ ": " ^ value v) fields) ^ " }"
  | Array l -> "[ " ^ String.concat ", " (List.map value l) ^ " ]"

(* what is written otherwise in newer messages *)
let rec closely : Bson.t -> string = function
  | Float f when Float.is_integer f -> Printf.sprintf "%.15g" f
  | Object_id s -> s
  | Date d -> Query.Date_text.iso d
  | Binary { subtype; data } -> Printf.sprintf "BinData(%d, \"%s\")" subtype (String.uppercase_ascii (hex data))
  | Document fields -> "{" ^ String.concat ", " (List.map (fun (name, v) -> name ^ ": " ^ closely v) fields) ^ "}"
  | Array l -> "[" ^ String.concat ", " (List.map closely l) ^ "]"
  | v -> value v

(* ---- not all of it ----------------------------------------------------------------------------------- *)

let most_text = 150

(* no character is cut in two *)
let cut most s =
  let rec boundary at = if at > 0 && Char.code s.[at] land 0xC0 = 0x80 then boundary (at - 1) else at in
  if String.length s <= most then s else String.sub s 0 (boundary most)

exception Enough

let brief ~most v =
  let b = Buffer.create 256 in
  let add s = Buffer.add_string b s; if Buffer.length b > most then raise_notrace Enough in
  let listed before one after items =
    add before;
    List.iteri (fun i item -> if i > 0 then add ", "; one item) items;
    add after
  in
  let rec go : Bson.t -> unit = function
    | Document (_ :: _ as fields) -> listed "{ " (fun (name, v) -> add name; add ": "; go v) " }" fields
    | Array (_ :: _ as l) -> listed "[ " go " ]" l
    | String s when String.length s > most_text -> add "\""; add (cut most_text s); add "...\""
    | v -> add (value v)
  in
  (try go v with Enough -> ());
  cut most (Buffer.contents b)

let for_others command =
  let one (name, v) = (name, if name = "pwd" || name = "payload" then Bson.String "xxx" else v) in
  Bson.Document (List.map one (Bson.fields command))
