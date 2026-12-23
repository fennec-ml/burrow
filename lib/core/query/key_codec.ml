(* A byte for the type, then the value. Zero ends documents and arrays, and two is the empty array's. *)
let tag v = match Bson.type_rank v with 0 -> 1 | r -> r + 2
let bracket rank = String.make 1 (Char.chr (if rank = 0 then 1 else rank + 2))

let complement s = String.map (fun c -> Char.unsafe_chr (255 - Char.code c)) s

(* a zero byte becomes 0 255, and 0 0 is the end *)
let add_text b s =
  if String.contains s '\000' then String.iter (fun c -> Buffer.add_char b c; if c = '\000' then Buffer.add_char b '\255') s
  else Buffer.add_string b s;
  Buffer.add_string b "\000\000"

let add_signed b n = Buffer.add_int64_be b (Int64.logxor n Int64.min_int)

(* the bits of a double sort as the double once the sign is turned, and all of them for the negative ones *)
let add_double b f =
  if Float.is_nan f then Buffer.add_int64_be b 0L
  else
    let bits = Int64.bits_of_float (f +. 0.) in
    Buffer.add_int64_be b (if Int64.compare bits 0L < 0 then Int64.lognot bits else Int64.logor bits Int64.min_int)

(* A number is the largest double that is not above it, then a zero if that is the number itself. Otherwise its digits
   follow: they set it apart from the others that this double stands for. *)
let add_digits b (d : Decimal.t) =
  match d with
  | Nan | Infinity _ -> ()
  | Finite { neg; digits; exp } ->
    let n = ref (String.length digits) in
    while !n > 1 && digits.[!n - 1] = '0' do decr n done;
    let magnitude = exp + String.length digits + 0x4000 in
    let s = Printf.sprintf "%c%c%s\000" (Char.chr (magnitude lsr 8)) (Char.chr (magnitude land 255)) (String.sub digits 0 !n) in
    Buffer.add_string b (if neg then complement s else s)

let add_number b (v : Bson.t) =
  let exactly f = add_double b f; Buffer.add_char b '\000' in
  let any () =
    let f = Option.value ~default:0. (Bson.as_float v) in
    match Bson.compare (Float f) v with
    | 0 -> exactly f
    | c ->
      add_double b (if c > 0 then Float.pred f else f);
      Buffer.add_char b '\001';
      add_digits b (Bson.decimal v)
  in
  let two_53 = 9007199254740992L in
  match v with
  | Float f -> exactly f
  | Int n when Int64.compare (Int64.abs (Int64.of_int n)) two_53 <= 0 -> exactly (float_of_int n)
  | Int64 n when Int64.compare (Int64.abs n) two_53 <= 0 && n <> Int64.min_int -> exactly (Int64.to_float n)
  | _ -> any ()

let add_int b n = Buffer.add_int32_be b (Int32.of_int n)

let rec add b v = Buffer.add_uint8 b (tag v); add_value b v

and add_value b (v : Bson.t) =
  match v with
  | Min_key | Null | Max_key -> ()
  | Int _ | Int64 _ | Float _ | Decimal128 _ -> add_number b v
  | String s | Symbol s | Code s -> add_text b s
  | Document d -> add_fields b d
  | Array l -> Pace.step (); List.iter (add b) l; Buffer.add_char b '\000'
  | Binary { subtype; data } ->
    let data = Bson.payload ~subtype data in
    add_int b (String.length data); Buffer.add_uint8 b (subtype land 255); Buffer.add_string b data
  | Object_id h -> Buffer.add_string b (Codec.object_id_bytes h)
  | Bool x -> Buffer.add_char b (if x then '\001' else '\000')
  | Date n -> add_signed b n
  | Timestamp { t; i } -> add_int b t; add_int b i
  | Regex { pattern; options } -> add_text b pattern; add_text b options
  | Code_with_scope (code, scope) -> add_text b code; add_fields b scope

(* the type of a field counts before its name, and that before its value *)
and add_fields b d =
  Pace.step ();
  List.iter (fun (name, v) -> Buffer.add_uint8 b (tag v); Buffer.add_string b name; Buffer.add_char b '\000'; add_value b v) d;
  Buffer.add_char b '\000'

let encode v =
  if v == Path.empty then "\002"
  else begin
    let b = Buffer.create 32 in
    add b v;
    Buffer.contents b
  end

let nan = encode (Float Float.nan)

let rec successor s =
  match String.length s - 1 with
  | -1 -> None
  | last when s.[last] = '\255' -> successor (String.sub s 0 last)
  | last ->
    let next = Bytes.of_string s in
    Bytes.set_uint8 next last (Char.code s.[last] + 1);
    Some (Bytes.unsafe_to_string next)
