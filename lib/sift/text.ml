(* From a value to JSON as an API speaks it, with no document in between, and back. *)

open Shape

let add = Buffer.add_string
let float f = if Float.is_finite f then Json.number_to_string f else "null"

let int64 b n =
  let i = Int64.to_int n in
  if Int64.equal (Int64.of_int i) n then Json.write_int b i else add b (Int64.to_string n)

let rec each write b = function
  | [] -> ()
  | [ v ] -> write b v
  | v :: others -> write b v; Buffer.add_char b ','; each write b others

let key b name = Json.write_text b name; Buffer.add_char b ':'
let list write b l = Buffer.add_char b '['; each write b l; Buffer.add_char b ']'
let entries write b l = Buffer.add_char b '{'; each (fun b (name, v) -> key b name; write b v) b l; Buffer.add_char b '}'

let rec bson b : Bson.t -> unit = function
  | Null | Min_key | Max_key -> add b "null"
  | Bool v -> add b (string_of_bool v)
  | Int n -> Json.write_int b n
  | Int64 n | Date n -> int64 b n
  | Float f -> add b (float f)
  | String s | Object_id s | Decimal128 s | Code s | Symbol s | Regex { pattern = s; _ } | Code_with_scope (s, _) -> Json.write_text b s
  | Binary { data; _ } -> Json.write_text b (Base64.encode data)
  | Timestamp { t; _ } -> Json.write_int b t
  | Document l -> entries bson b l
  | Array l -> list bson b l

let rec write : type a. a shape -> Buffer.t -> a -> unit = fun shape b v ->
  match shape with
  | TString -> Json.write_text b v
  | TId -> Json.write_text b v
  | TInt -> Json.write_int b v
  | TFloat _ -> add b (float v)
  | TBool -> add b (string_of_bool v)
  | TDate -> int64 b v
  | TBson -> bson b v
  | TUnit -> add b "null"
  | TList item -> list (write item) b v
  | TOption item -> ( match v with Some v -> write item b v | None -> add b "null")
  | TMap item -> entries (write item) b v
  | TCheck (_, _, _, inner) -> write inner b v
  | TNorm (f, inner) -> write inner b (f v)
  | TConv (to_inner, _, inner) -> write inner b (to_inner v)
  | TObj record -> Buffer.add_char b '{'; fields record.members b ~first:true v; Buffer.add_char b '}'
  | TVariant { tag; cases } ->
    let (Case c) = case_of cases v in
    Buffer.add_char b '{'; key b tag; Json.write_text b c.name;
    fields c.body.members b ~first:false (Option.get (c.project v));
    Buffer.add_char b '}'
  | TLazy shape -> write (Lazy.force shape) b v
  | TCoerce inner -> write inner b v

and fields : type r. r member list -> Buffer.t -> first:bool -> r -> unit = fun members b ~first v ->
  match members with
  | [] -> ()
  | Member m :: others ->
    let field = m.get v in
    if m.omit field then fields others b ~first v
    else begin
      if not first then Buffer.add_char b ',';
      add b m.quoted;
      write m.field.item b field;
      fields others b ~first:false v
    end

let in_a_buffer write v =
  let b = Buffer.create 512 in
  write b v;
  Buffer.contents b

let of_bson v = in_a_buffer bson v
let of_value shape v = in_a_buffer (write shape) v

(* a whole number is an Int as far as it goes: in a browser that is not far *)
let number s : Bson.t =
  match int_of_string_opt s with
  | Some n when s <> "-0" -> Int n
  | _ -> Float (float_of_string s)

let makers : Bson.t Json.makers =
  { null = Null; bool = Bson.bool; number; string = Bson.str; list = Bson.array; obj = Bson.doc }

let read s =
  if not (String.is_valid_utf_8 s) then Error "a JSON text is UTF-8"
  else
    match Json.read ~half:(fun () -> raise (Json.Parse_error "half of a letter")) makers s with
    | v -> Ok v
    | exception Json.Parse_error why -> Error why
