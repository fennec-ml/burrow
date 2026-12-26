exception Malformed of string

let () = Printexc.register_printer (function Malformed why -> Some ("BSON that cannot be read: " ^ why) | _ -> None)
let malformed what = raise (Malformed what)

(* ---- ObjectId and Decimal128 --------------------------------------------------------- *)

(* what each letter is worth, and 255 if it is no digit *)
let worth =
  String.init 256 (fun c ->
      match Char.unsafe_chr c with
      | '0' .. '9' -> Char.unsafe_chr (c - 48)
      | 'a' .. 'f' -> Char.unsafe_chr (c - 87)
      | 'A' .. 'F' -> Char.unsafe_chr (c - 55)
      | _ -> '\255')

let[@inline] digit h i = Char.code (String.unsafe_get worth (Char.code (String.unsafe_get h i)))

(* two digits are a byte; [all] has the bits of each digit *)
let rec put_digits out at h i all =
  if i >= 24 then all
  else begin
    let high = digit h i and low = digit h (i + 1) in
    Bytes.unsafe_set out at (Char.unsafe_chr (((high lsl 4) lor low) land 255));
    put_digits out (at + 1) h (i + 2) (all lor high lor low)
  end

let object_id_bytes ?(before = "") h =
  let first = String.length before in
  let out = Bytes.create (first + 12) in
  Bytes.blit_string before 0 out 0 first;
  if String.length h <> 24 || put_digits out first h 0 0 > 15 then invalid_arg "Codec: an ObjectId is 24 hexadecimal digits";
  Bytes.unsafe_to_string out

let%fixture hex_of_codec s =
  let digits = String.concat "" (String.split_on_char ' ' s) in
  String.init (String.length digits / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub digits (2 * i) 2)))

let%fixture to_hex s = String.concat "" (List.map (fun c -> Printf.sprintf "%02x" (Char.code c)) (List.of_seq (String.to_seq s)))

let%test_unit "an ObjectId has 24 hexadecimal digits, small or large" =
  let id = "0123456789abcdefABCDEF01" in
  let is what expected got = Hunt_unit.check_eq what ~show:to_hex ~expected:(hex_of_codec (String.lowercase_ascii expected)) ~got in
  is "its bytes" id (object_id_bytes id);
  is "and some before them" ("07ff" ^ id) (object_id_bytes ~before:"\007\255" id);
  let is_refused id = match object_id_bytes id with _ -> false | exception Invalid_argument _ -> true in
  Hunt_unit.check "not 24" (List.for_all is_refused [ ""; String.sub id 0 23; id ^ "0" ]);
  for at = 0 to 23 do
    for c = 0 to 255 do
      let c = Char.chr c in
      let is_digit = match c with '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true | _ -> false in
      if is_refused (String.mapi (fun i own -> if i = at then c else own) id) = is_digit then Hunt_unit.fail (Printf.sprintf "%C at %d" c at)
    done
  done

let hex s at =
  let digits = "0123456789abcdef" in
  let out = Bytes.create 24 in
  for i = 0 to 11 do
    let b = Char.code s.[at + i] in
    Bytes.unsafe_set out (2 * i) digits.[b lsr 4];
    Bytes.unsafe_set out ((2 * i) + 1) digits.[b land 15]
  done;
  Bytes.unsafe_to_string out

(* The digits are an integer of 113 bits: eight parts of 16 bits, the lowest first, so that every step fits the 32-bit
   integers of JavaScript. The exponent sits above them, 6176 more than it is, and the sign on top. *)
let bias = 6176

let decimal_bytes (d : Decimal.t) =
  let out = Bytes.make 16 '\000' in
  let top neg bits = Bytes.set_uint16_le out 14 (bits lor if neg then 0x8000 else 0) in
  (match d with
   | Nan -> top false 0x7c00
   | Infinity { neg } -> top neg 0x7800
   | Finite { neg; digits; exp } ->
     (* an exponent out of range by less than the digits leave room for *)
     let digits, exp =
       if exp > 6111 && digits <> "" && digits <> "0" then (digits ^ String.make (exp - 6111) '0', 6111)
       else (digits, max (-bias) (min 6111 exp))
     in
     let parts = Array.make 8 0 in
     String.iter
       (fun c ->
         let carry = ref (Char.code c - 48) in
         for i = 0 to 7 do
           let n = (parts.(i) * 10) + !carry in
           parts.(i) <- n land 0xffff;
           carry := n lsr 16
         done)
       digits;
     Array.iteri (fun i p -> Bytes.set_uint16_le out (2 * i) p) parts;
     top neg (parts.(7) lor ((exp + bias) lsl 1)));
  Bytes.unsafe_to_string out

let decimal_at s at =
  let top = String.get_uint16_le s (at + 14) in
  let sign = if top land 0x8000 <> 0 then "-" else "" in
  if top land 0x7c00 = 0x7c00 then "NaN"
  else if top land 0x7800 = 0x7800 then sign ^ "Infinity"
  else begin
    (* digits that are out of range count as zero, and the other form of the exponent is only for those *)
    let wide = top land 0x6000 = 0x6000 in
    let biased = if wide then ((top land 0x1fff) lsl 1) lor (String.get_uint16_le s (at + 12) lsr 15) else (top lsr 1) land 0x3fff in
    let exp = biased - bias in
    let parts = Array.init 8 (fun i -> if wide then 0 else String.get_uint16_le s (at + (2 * i)) land if i = 7 then 1 else 0xffff) in
    let digits = Bytes.make 35 '0' in
    for k = 34 downto 0 do
      let rest = ref 0 in
      for i = 7 downto 0 do
        let n = (!rest lsl 16) lor parts.(i) in
        parts.(i) <- n / 10;
        rest := n mod 10
      done;
      Bytes.set digits k (Char.chr (48 + !rest))
    done;
    let digits = if Bytes.get digits 0 = '0' then Bytes.to_string digits else "0" in
    let text = Printf.sprintf "%s%sE%d" sign digits exp in
    match Decimal.of_string text with Some d -> Decimal.to_string d | None -> malformed "decimal"
  end

(* ---- writing ------------------------------------------------------------------------------ *)

(* No document can have more levels, itself included, for none could read it again; and no message has more bytes. A value can be
   in another twice, and that in the next one twice, so that a small one takes more bytes than there are. *)
let deepest = 200
let most_bytes = 64 * 1024 * 1024
let too_deep () = Refused.refuse 15 "BSONObj exceeds maximum nested object depth"
let too_large () = Refused.refuse 10334 "a document of more than %d bytes" most_bytes

type memory = (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t
type apart = { documents : int; size : int; pieces : (memory * int) list }

(* One growing buffer; a length is written once what it counts is there. [level] is how many documents and arrays are open. [apart] is what stays elsewhere,
   with the place where it belongs, the last first. *)
type out = { mutable bytes : Bytes.t; mutable at : int; mutable level : int; deepest : int; mutable apart : (int * apart) list }

let room o n =
  let have = Bytes.length o.bytes in
  if o.at + n > have then begin
    if o.at + n > most_bytes then too_large ();
    let more = Bytes.create (max (o.at + n) (2 * have)) in
    Bytes.blit o.bytes 0 more 0 o.at;
    o.bytes <- more
  end;
  let at = o.at in
  o.at <- at + n;
  at

let add_byte o n = let at = room o 1 in Bytes.unsafe_set o.bytes at (Char.unsafe_chr (n land 0xff))
let add_int32 o n = let at = room o 4 in Bytes.set_int32_le o.bytes at (Int32.of_int n)
let add_int64 o n = let at = room o 8 in Bytes.set_int64_le o.bytes at n
let add_raw o s = let n = String.length s in let at = room o n in Bytes.blit_string s 0 o.bytes at n
let add_string o s = add_int32 o (String.length s + 1); add_raw o s; add_byte o 0

(* A name and a pattern end with a zero byte, and so none can be in them. *)
let rec has_zero s last = last >= 0 && (String.unsafe_get s last = '\000' || has_zero s (last - 1))
let has_zero s = has_zero s (String.length s - 1)
let check_name s = if has_zero s then Refused.refuse 9867600 "Field name can't contain null bytes"
let check_pattern s = if has_zero s then Refused.refuse 51109 "Regular expression cannot contain a null byte"
let add_ended o s = add_raw o s; add_byte o 0
let add_name o s = check_name s; add_ended o s

let measured o write =
  Pace.step ();
  let from = room o 4 in
  o.level <- o.level + 1;
  write ();
  (* an empty one, of five bytes, does not count *)
  if o.level > o.deepest && o.at > from + 5 then too_deep ();
  o.level <- o.level - 1;
  Bytes.set_int32_le o.bytes from (Int32.of_int (o.at - from))

let in_order options = String.concat "" (List.sort String.compare (List.init (String.length options) (fun i -> String.make 1 options.[i])))

let tag : Bson.t -> int = function
  | Float _ -> 0x01
  | String _ -> 0x02
  | Document _ -> 0x03
  | Array _ -> 0x04
  | Binary _ -> 0x05
  | Object_id _ -> 0x07
  | Bool _ -> 0x08
  | Date _ -> 0x09
  | Null -> 0x0a
  | Regex _ -> 0x0b
  | Code _ -> 0x0d
  | Symbol _ -> 0x0e
  | Code_with_scope _ -> 0x0f
  | Int n -> if Bson.is_int32 n then 0x10 else 0x12
  | Timestamp _ -> 0x11
  | Int64 _ -> 0x12
  | Decimal128 _ -> 0x13
  | Max_key -> 0x7f
  | Min_key -> 0xff

let start o tag name = add_byte o tag; add_name o name

(* The elements of an array have their numbers for names. *)
let rec add_digits o n =
  if n >= 10 then add_digits o (n / 10);
  add_byte o (48 + (n mod 10))

let start_nth o tag n = add_byte o tag; add_digits o n; add_byte o 0

let rec add_field o name v = start o (tag v) name; add_value o v
and add_fields o i = function [] -> add_byte o 0 | (name, v) :: rest -> Pace.at i; add_field o name v; add_fields o (i + 1) rest
and add_elements o i = function [] -> add_byte o 0 | v :: rest -> Pace.at i; start_nth o (tag v) i; add_value o v; add_elements o (i + 1) rest
and add_document o d = measured o (fun () -> add_fields o 0 d)

and add_value o (v : Bson.t) =
  match v with
  | Float f -> add_int64 o (Int64.bits_of_float f)
  | String s | Code s | Symbol s -> add_string o s
  | Document d -> add_document o d
  | Array l -> measured o (fun () -> add_elements o 0 l)
  | Binary { subtype; data } ->
    add_int32 o (String.length data + if subtype = 2 then 4 else 0);
    add_byte o subtype;
    if subtype = 2 then add_int32 o (String.length data);
    add_raw o data
  | Object_id h -> add_raw o (object_id_bytes h)
  | Bool x -> add_byte o (Bool.to_int x)
  | Date ms | Int64 ms -> add_int64 o ms
  | Null | Min_key | Max_key -> ()
  | Regex { pattern; options } -> check_pattern pattern; check_pattern options; add_ended o pattern; add_ended o (in_order options)
  | Code_with_scope (code, scope) -> measured o (fun () -> add_string o code; add_document o scope)
  | Int n -> if Bson.is_int32 n then add_int32 o n else add_int64 o (Int64.of_int n)
  | Timestamp { t; i } -> add_int32 o i; add_int32 o t
  | Decimal128 s -> (
    match Decimal.of_string s with
    | Some d -> add_raw o (decimal_bytes d)
    | None -> invalid_arg ("Codec: no decimal: " ^ s))

type part = Value of Bson.t | Raw of string | Raws of string list | Apart of apart | Parts of (string * part) list

let rec size_since before all = if all == before then 0 else match all with (_, { size; _ }) :: rest -> size + size_since before rest | [] -> 0

let rec add_part o name = function
  | Value v -> add_field o name v
  | Raw doc -> start o 0x03 name; add_raw o doc
  | Parts l -> start o 0x03 name; add_parts o l
  | Raws docs ->
    start o 0x04 name;
    measured o (fun () -> List.iteri (fun i doc -> start_nth o 0x03 i; add_raw o doc) docs; add_byte o 0)
  | Apart array ->
    start o 0x04 name;
    add_int32 o (array.size + 5);
    o.apart <- (o.at, array) :: o.apart;
    add_byte o 0

and add_parts o l =
  let from = o.at and before = o.apart in
  measured o (fun () -> List.iter (fun (name, p) -> add_part o name p) l; add_byte o 0);
  if o.apart != before then Bytes.set_int32_le o.bytes from (Int32.of_int (o.at - from + size_since before o.apart))

let written ~deepest write =
  let o = { bytes = Bytes.create 256; at = 0; level = 0; deepest; apart = [] } in
  write o;
  Bytes.sub_string o.bytes 0 o.at

let encode ?(deepest = deepest) (doc : Bson.t) =
  match doc with
  | Document d -> written ~deepest (fun o -> add_document o d)
  | _ -> invalid_arg "Codec: only a document can stand alone"

let%test_unit "the bytes are those of the specification" =
  let is what bytes doc = Hunt_unit.check_eq what ~show:to_hex ~expected:(hex_of_codec bytes) ~got:(encode (Bson.doc doc)) in
  is "empty" "05000000 00" [];
  is "int32" "0c000000 10 6100 01000000 00" [ ("a", Int 1) ];
  is "int64" "10000000 12 6100 00f2052a01000000 00" [ ("a", Int 5_000_000_000) ];
  is "the array of the specification" "26000000 04 42534f4e00 1b000000 02 3000 08000000 617765736f6d6500 10 3100 c2070000 00 00"
    [ ("BSON", Array [ String "awesome"; Int 1986 ]) ];
  is "old binary" "13000000 05 7800 06000000 02 02000000 ffff 00" [ ("x", Binary { subtype = 2; data = "\255\255" }) ]

(* The same without the writing. A [level] is how many documents and arrays are around a value. *)
let length ?(deepest = max_int) ?(strict = false) doc =
  let rec digits i = if i < 10 then 1 else 1 + digits (i / 10) in
  let rec value level n (v : Bson.t) =
    if level > deepest then too_deep ();
    if n > most_bytes then too_large ();
    match v with
    | Null | Min_key | Max_key -> n
    | Bool _ -> n + 1
    | Int i -> if Bson.is_int32 i then n + 4 else n + 8
    | Int64 _ | Float _ | Date _ | Timestamp _ -> n + 8
    | Object_id _ -> n + 12
    | Decimal128 _ -> n + 16
    | String s | Code s | Symbol s -> n + 5 + String.length s
    | Binary { subtype; data } -> n + 5 + String.length data + if subtype = 2 then 4 else 0
    | Regex { pattern; options } ->
      if strict then begin check_pattern pattern; check_pattern options end;
      n + 2 + String.length pattern + String.length options
    | Document fields -> named (level + 1) (n + 5) 0 fields
    | Array elements -> numbered (level + 1) (n + 5) 0 elements
    | Code_with_scope (code, scope) -> named (level + 2) (n + 14 + String.length code) 0 scope
  and named level n i = function
    | [] -> Pace.step (); n
    | (name, v) :: rest ->
      Pace.at i;
      if strict then check_name name;
      named level (value level (n + 2 + String.length name) v) (i + 1) rest
  and numbered level n i = function
    | [] -> Pace.step (); n
    | v :: rest -> Pace.at i; numbered level (value level (n + 2 + digits i) v) (i + 1) rest
  in
  value 0 0 doc

let%fixture oid = "0123456789abcdef01234567"

let%fixture every () : (string * Bson.t) list =
  [ ("float", Float 3.14); ("nan", Float nan); ("string", String "h\xc3\xa9llo\000w"); ("doc", Bson.doc [ ("a", Bson.doc []) ]); ("array", Array [ Int 1; String "two"; Array [] ]);
    ("binary", Binary { subtype = 0; data = "\000\001\255tail" }); ("old binary", Binary { subtype = 2; data = "xy" });
    ("uuid", Binary { subtype = 4; data = String.make 16 'u' }); ("oid", Object_id oid); ("bool", Bool true);
    ("date", Date (-1L)); ("null", Null); ("regex", Regex { pattern = "^a.*z$"; options = "i" }); ("code", Code "f()");
    ("scoped", Code_with_scope ("x", [ ("x", Bson.int 9) ])); ("symbol", Symbol "s"); ("int", Int (-42)); ("int64", Int64 Int64.min_int);
    ("timestamp", Timestamp { t = 0xffffffff; i = 7 }); ("decimal", Decimal128 "1.10"); ("min", Min_key); ("max", Max_key) ]

let%test_unit "the length without the bytes" =
  let is what doc = Hunt_unit.check_eq what ~show:string_of_int ~expected:(String.length (encode doc)) ~got:(length doc) in
  is "every type" (Bson.doc (every ()));
  is "each in an array of 101" (Bson.doc (List.map (fun (name, v) -> (name, Bson.Array (List.init 101 (fun _ -> v)))) (every ())));
  let levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.int 1) (List.init n Fun.id) in
  let deeper d = match length ~deepest:3 d with _ -> false | exception Refused.Refused (15, _) -> true in
  Hunt_unit.check "3 levels, and an empty one" ((not (deeper (levels 3))) && not (deeper (Bson.doc [ ("a", Bson.doc [ ("a", Bson.doc [ ("a", Bson.doc []) ]) ]) ])));
  Hunt_unit.check "4 levels" (deeper (levels 4))

let%test_unit "a value that is in it more often than there is room [budget 800ms: 16 MB are written before there is no room]" =
  let twice v = Bson.doc [ ("a", v); ("b", v) ] in
  let large = List.fold_left (fun v _ -> twice v) (Bson.str "x") (List.init 100 Fun.id) in
  let too_large = function Refused.Refused (10334, _) -> true | _ -> false in
  Hunt_unit.check_raises "written" too_large (fun () -> encode large);
  Hunt_unit.check_raises "measured" too_large (fun () -> length large)

let assemble parts = written ~deepest:max_int (fun o -> add_parts o parts; if o.apart <> [] then invalid_arg "Codec: an array that is elsewhere")

let%test_unit "documents put together from encoded ones" =
  let a = Bson.doc [ ("a", Int 1) ] and b = Bson.doc [ ("b", Bson.str "x") ] in
  let got = assemble [ ("cursor", Parts [ ("firstBatch", Raws [ encode a; encode b ]); ("id", Value (Int64 0L)) ]); ("o", Raw (encode a)) ] in
  Hunt_unit.check_eq "the same as encoded in one go" ~show:to_hex ~got
    ~expected:(encode (Bson.doc [ ("cursor", Bson.doc [ ("firstBatch", Array [ a; b ]); ("id", Int64 0L) ]); ("o", a) ]))

(* about as much as it takes, so that the buffer need not grow *)
let rec likely = function
  | Value _ | Apart _ -> 32
  | Raw doc -> String.length doc + 16
  | Raws docs -> List.fold_left (fun n doc -> n + String.length doc + 10) 16 docs
  | Parts parts -> List.fold_left (fun n (_, part) -> n + likely part) 32 parts

let assemble_after n parts =
  let o = { bytes = Bytes.create (n + likely (Parts parts) + 128); at = n; level = 0; deepest = max_int; apart = [] } in
  add_parts o parts;
  (o.bytes, o.at, List.rev o.apart)

let%test_unit "an array that is elsewhere has its place, and all lengths count it" =
  let docs = [ encode (Bson.doc [ ("a", Int 1) ]); encode (Bson.doc []) ] in
  let around array =
    [ ("x", Parts [ ("y", Value (Int 1)) ]); ("c", Parts [ ("d", Parts [ ("e", array); ("f", Value Null) ]) ]); ("g", Value (Int 2)); ("h", array) ]
  in
  let elements = "\0030\000" ^ List.hd docs ^ "\0031\000" ^ List.nth docs 1 in
  let whole, until, none = assemble_after 3 (around (Raws docs)) in
  let bytes, last, apart = assemble_after 3 (around (Apart { documents = 2; size = String.length elements; pieces = [] })) in
  let rec joined from = function
    | [] -> Bytes.sub_string bytes from (last - from)
    | (at, _) :: rest -> Bytes.sub_string bytes from (at - from) ^ elements ^ joined at rest
  in
  Hunt_unit.check "two places" (none = [] && List.length apart = 2);
  Hunt_unit.check_eq "the same as with it" ~show:to_hex ~expected:(Bytes.sub_string whole 3 (until - 3)) ~got:(joined 3 apart)

(* ---- reading ---------------------------------------------------------------------------------

   Every reader is given the end of the document it is in and stays before it. [depth] is how many documents are around it. After so
   many bytes others go on. *)

let before_a_pause = 0x8000

let need at n stop = if n < 0 || n > stop - at then malformed "a length leads out of the document"
let int32 s at stop = need at 4 stop; Int32.to_int (String.get_int32_le s at)

let rec name_end s at stop =
  if at >= stop then malformed "a name without an end" else if String.unsafe_get s at = '\000' then at else name_end s (at + 1) stop

let text s at stop =
  let n = int32 s at stop in
  need (at + 4) n stop;
  if n < 1 || s.[at + 3 + n] <> '\000' then malformed "a string without an end";
  String.sub s (at + 4) (n - 1)

(* a document within another: where it stops *)
let inner s at stop =
  let n = int32 s at stop in
  if n < 5 then malformed "a document of no length";
  need at n stop;
  if s.[at + n - 1] <> '\000' then malformed "a document without an end";
  at + n

let unsigned n = if Sys.int_size > 32 then n land ((1 lsl 32) - 1) else n
let counted s at stop = let n = int32 s at stop in if n < 0 then malformed "a length below zero" else n

let size s tag at stop =
  let n =
    match tag with
    | 0x01 | 0x09 | 0x11 | 0x12 -> 8
    | 0x02 | 0x0d | 0x0e -> 4 + counted s at stop
    | 0x03 | 0x04 | 0x0f -> counted s at stop
    | 0x05 -> 5 + counted s at stop
    | 0x07 -> 12
    | 0x08 -> 1
    | 0x06 | 0x0a | 0x7f | 0xff -> 0
    | 0x0b -> name_end s (name_end s at stop + 1) stop + 1 - at
    | 0x0c -> 16 + counted s at stop
    | 0x10 -> 4
    | 0x13 -> 16
    | t -> malformed (Printf.sprintf "there is no type %#x" t)
  in
  need at n stop;
  n

let next_pause at stop = Pace.now (); min stop (at + before_a_pause)

let rec value s tag at stop depth : Bson.t =
  match tag with
  | 0x01 -> Float (Int64.float_of_bits (String.get_int64_le s at))
  | 0x02 -> String (text s at stop)
  | 0x03 -> Document (document s at stop depth)
  | 0x04 -> Array (elements s at stop depth)
  | 0x05 ->
    let n = int32 s at stop and subtype = Char.code s.[at + 4] in
    let from = at + 5 in
    if subtype <> 2 then Binary { subtype; data = String.sub s from n }
    else if n < 4 || int32 s from stop <> n - 4 then malformed "an old binary with two lengths"
    else Binary { subtype; data = String.sub s (from + 4) (n - 4) }
  | 0x07 -> Object_id (hex s at)
  | 0x08 -> ( match s.[at] with '\000' -> Bool false | '\001' -> Bool true | _ -> malformed "neither true nor false")
  | 0x09 -> Date (String.get_int64_le s at)
  | 0x06 | 0x0a -> Null
  | 0x0b ->
    let e = name_end s at stop in
    let e' = name_end s (e + 1) stop in
    Regex { pattern = String.sub s at (e - at); options = String.sub s (e + 1) (e' - e - 1) }
  | 0x0c ->
    (* DBPointer, which no program has written for fifteen years *)
    let name = text s at stop in
    Document [ ("$ref", String name); ("$id", Object_id (hex s (at + 5 + String.length name))) ]
  | 0x0d -> Code (text s at stop)
  | 0x0e -> Symbol (text s at stop)
  | 0x0f ->
    let stop = at + int32 s at stop in
    let code = text s (at + 4) stop in
    Code_with_scope (code, document s (at + 9 + String.length code) stop (depth + 1))
  | 0x10 -> Int (Int32.to_int (String.get_int32_le s at))
  | 0x11 -> Timestamp { i = unsigned (int32 s at stop); t = unsigned (int32 s (at + 4) stop) }
  | 0x12 -> Int64 (String.get_int64_le s at)
  | 0x13 -> Decimal128 (decimal_at s at)
  | 0x7f -> Max_key
  | _ -> Min_key

and document s at stop depth =
  if depth > deepest then too_deep ();
  let stop = inner s at stop - 1 in
  let rec go at pause all =
    if at >= pause then
      if at < stop then go at (next_pause at stop) all else if at = stop then List.rev all else malformed "a value leads out of the document"
    else
      let tag = Char.code s.[at] in
      let e = name_end s (at + 1) stop in
      let n = size s tag (e + 1) stop in
      go (e + 1 + n) pause ((String.sub s (at + 1) (e - at - 1), value s tag (e + 1) stop (depth + 1)) :: all)
  in
  go (at + 4) (min stop (at + before_a_pause)) []

and elements s at stop depth =
  if depth > deepest then too_deep ();
  let stop = inner s at stop - 1 in
  let rec go at pause all =
    if at >= pause then
      if at < stop then go at (next_pause at stop) all else if at = stop then List.rev all else malformed "a value leads out of the document"
    else
      let tag = Char.code s.[at] in
      let e = name_end s (at + 1) stop in
      let n = size s tag (e + 1) stop in
      go (e + 1 + n) pause (value s tag (e + 1) stop (depth + 1) :: all)
  in
  go (at + 4) (min stop (at + before_a_pause)) []

let length_at s at = int32 s at (String.length s)

(* the names that lead to the first one that is nested too deeply *)
let rec way_down s at stop depth =
  let stop = inner s at stop - 1 in
  let rec go at =
    if at >= stop then None
    else
      let tag = Char.code s.[at] in
      let e = name_end s (at + 1) stop in
      let inside =
        match tag with
        | 0x03 | 0x04 when depth = deepest -> Some []
        | 0x03 | 0x04 -> way_down s (e + 1) stop (depth + 1)
        | _ -> None
      in
      match inside with Some names -> Some (String.sub s (at + 1) (e - at - 1) :: names) | None -> go (e + 1 + size s tag (e + 1) stop)
  in
  go (at + 4)

let decode_at s at : Bson.t * int =
  let stop = String.length s in
  match document s at stop 0 with
  | fields -> (Document fields, at + length_at s at)
  | exception Refused.Refused (code, why) ->
    let way = Option.fold ~none:"" ~some:(String.concat ".") (way_down s at stop 0) in
    Refused.refuse code "%s in element with field name '%s' in object with unknown _id" why way

let decode s : Bson.t =
  if length_at s 0 <> String.length s then malformed "a length that is not that of the document";
  Document (document s 0 (String.length s) 0)

let%fixture round doc = decode (encode doc)

(* from the driver specifications, tests/decimal128-1.json *)
let%test_unit "decimals" =
  List.iter
    (fun (bytes, text) ->
      let d = Option.get (Decimal.of_string text) in
      Hunt_unit.check_eq text ~show:to_hex ~expected:(hex_of_codec bytes) ~got:(decimal_bytes d);
      Hunt_unit.check_eq (text ^ " back") ~show:Bson.to_string ~expected:(Bson.doc [ ("d", Decimal128 text) ]) ~got:(round (Bson.doc [ ("d", Decimal128 text) ])))
    [ ("00000000000000000000000000004030", "0"); ("000000000000000000000000000040b0", "-0"); ("01000000000000000000000000003e30", "0.1");
      ("d2040000000000000000000000003430", "0.001234"); ("0000000000000000000000000000007c", "NaN");
      ("00000000000000000000000000000078", "Infinity"); ("000000000000000000000000000000f8", "-Infinity");
      ("f2af967ed05c82de3297ff6fde3cfc2f", "0.1234567890123456789012345678901234");
      ("ffffffff638e8d37c087adbe09edff5f", "9.999999999999999999999999999999999E+6144");
      ("01000000000000000000000000000000", "1E-6176"); ("0000000000000000000000000000fe5f", "0E+6111") ]

let%test_unit "an integer beyond 32 bits comes back as an int64" =
  Hunt_unit.check "large" (Bson.same (Bson.doc [ ("a", Int64 5_000_000_000L) ]) (round (Bson.doc [ ("a", Int 5_000_000_000) ])))

let%fixture too_deep_of_codec = function Refused.Refused (15, _) -> true | _ -> false

(* a document of so many levels, itself included *)
let%fixture levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc [ ("x", Int 1) ]) (List.init (n - 1) Fun.id)

let%test_unit "what is written has 200 levels at the most, and can be read again" =
  Hunt_unit.check "200" (round (levels 200) = levels 200);
  Hunt_unit.check_raises "201" too_deep_of_codec (fun () -> encode (levels 201));
  let in_a_message n = assemble [ ("find", Value (Bson.str "c")); ("filter", Value (levels n)) ] in
  Hunt_unit.check "a message has them beside the outermost" (Bson.get (decode (in_a_message 200)) "filter" = Some (levels 200));
  let way = "filter" ^ String.concat "" (List.init 200 (fun _ -> ".a")) in
  let why = Printf.sprintf "BSONObj exceeds maximum nested object depth in element with field name '%s' in object with unknown _id" way in
  Hunt_unit.check_raises "and it is said where there are more" (( = ) (Refused.Refused (15, why))) (fun () -> decode_at (in_a_message 201) 0);
  Hunt_unit.check_raises "a well" too_deep_of_codec (fun () -> decode (in_a_message 100_000))

let%fixture malformed_of_codec = function Malformed _ -> true | _ -> false

let%test_unit "a length below zero" =
  let of_type tag n =
    let b = Bytes.make 40 '\000' in
    Bytes.set_int32_le b 0 40l;
    Bytes.blit_string (tag ^ "a") 0 b 4 2;
    Bytes.set_int32_le b 7 n;
    Bytes.to_string b
  in
  List.iter
    (fun tag -> List.iter (fun n -> Hunt_unit.check_raises (Printf.sprintf "%S %ld" tag n) malformed_of_codec (fun () -> decode (of_type tag n))) [ -1l; -4l; -5l; -20l; Int32.min_int ])
    [ "\002"; "\003"; "\004"; "\005"; "\013"; "\014"; "\015" ]

let%test_unit "what the bytes say has to be so" =
  let refused what bytes =
    Hunt_unit.check_raises what (function Malformed _ -> true | _ -> false) (fun () -> decode bytes)
  in
  let good = encode (Bson.doc [ ("b", Bson.Bool true) ]) in
  refused "a boolean of 2" (String.map (fun c -> if c = '\001' then '\002' else c) good);
  refused "more than one document" (good ^ "rest");
  let old = encode (Bson.doc [ ("x", Bson.Binary { subtype = 2; data = "ab" }) ]) in
  Hunt_unit.check "an old binary" (decode old = Bson.doc [ ("x", Bson.Binary { subtype = 2; data = "ab" }) ]);
  refused "with two lengths" (String.mapi (fun i c -> if i = 12 then '\003' else c) old);
  let regex options = encode (Bson.doc [ ("r", Bson.Regex { pattern = "a"; options }) ]) in
  Hunt_unit.check "options in order" (regex "xim" = regex "imx")

let is_name s at stop name =
  let n = String.length name in
  stop - at = n
  &&
  let rec go i = i = n || (String.unsafe_get s (at + i) = String.unsafe_get name i && go (i + 1)) in
  go 0

let decode_fields names s : Bson.t =
  let stop = inner s 0 (String.length s) - 1 in
  let rec wanted at stop = function [] -> None | name :: rest -> if is_name s at stop name then Some name else wanted at stop rest in
  (* a name can come twice, and then others are still [left] *)
  let rec go at left all =
    if at >= stop || left == [] then List.rev all
    else
      let tag = Char.code s.[at] in
      let e = name_end s (at + 1) stop in
      let n = size s tag (e + 1) stop in
      match wanted (at + 1) e names with
      | Some name -> go (e + 1 + n) (List.filter (( != ) name) left) ((name, value s tag (e + 1) stop 1) :: all)
      | None -> go (e + 1 + n) left all
  in
  Document (go 4 names [])

let%test_unit "every type comes back as it was" =
  let d = Bson.doc (every ()) in
  Hunt_unit.check_eq "all together" ~show:Bson.to_string ~equal:Bson.same ~expected:d ~got:(round d);
  List.iter (fun (name, v) -> Hunt_unit.check_eq name ~show:Bson.to_string ~equal:Bson.same ~expected:(Bson.doc [ (name, v) ]) ~got:(decode_fields [ name ] (encode d))) (every ())

let%test_unit "only the wanted fields" =
  let d = encode (Bson.doc [ ("a", Int 1); ("ab", Int 2); ("b", Bson.doc [ ("a", Int 3) ]); ("c", Int 4) ]) in
  Hunt_unit.check_eq "in the order of the document" ~show:Bson.to_string ~expected:(Bson.doc [ ("ab", Int 2); ("c", Int 4) ]) ~got:(decode_fields [ "c"; "ab"; "none" ] d);
  let twice = Bson.doc [ ("a", Int 1); ("a", Int 2); ("b", Int 3) ] in
  Hunt_unit.check_eq "a name that comes twice hides no other" ~show:Bson.to_string ~expected:twice ~got:(decode_fields [ "a"; "b" ] (encode twice))

(* every truncation, every changed byte, and what has nothing of a document: an answer or one of the two refusals *)
let%test_unit "made up bytes do no harm [budget 250ms: damaged documents by chance]" =
  let good = encode (Bson.doc (every ())) in
  let try_ s =
    List.iter
      (fun read -> match read s with (_ : Bson.t) -> () | exception e when malformed_of_codec e || too_deep_of_codec e -> ())
      [ decode; (fun s -> fst (decode_at s 0)); decode_fields [ "timestamp"; "x" ] ]
  in
  for n = 0 to String.length good - 1 do
    Hunt_unit.check_raises "cut short" malformed_of_codec (fun () -> decode (String.sub good 0 n))
  done;
  for i = 0 to String.length good - 1 do
    List.iter (fun c -> let b = Bytes.of_string good in Bytes.set b i c; try_ (Bytes.to_string b)) [ '\000'; '\001'; '\127'; '\128'; '\255'; Char.chr (Char.code good.[i] lxor 5) ]
  done;
  let random = Random.State.make [| 7 |] in
  let any n = Random.State.int random n in
  for _ = 1 to 20_000 do
    let b = if any 4 = 0 then Bytes.init (5 + any 60) (fun _ -> Char.chr (any 256)) else Bytes.of_string good in
    (* four bytes at once make another length *)
    for _ = 0 to any 3 do Bytes.set_int32_le b (any (Bytes.length b - 4)) (Int32.of_int (match any 4 with 0 -> -any 100 | 1 -> any 100 | 2 -> min_int | _ -> Random.State.bits random)) done;
    if any 2 = 0 then Bytes.set_int32_le b 0 (Int32.of_int (Bytes.length b));
    try_ (Bytes.to_string b)
  done

let within name s =
  let stop = inner s 0 (String.length s) - 1 in
  let rec go at =
    if at >= stop then None
    else
      let tag = Char.code s.[at] in
      let e = name_end s (at + 1) stop in
      let n = size s tag (e + 1) stop in
      if tag = 0x03 && is_name s (at + 1) e name then Some (String.sub s (e + 1) n) else go (e + 1 + n)
  in
  go 4
