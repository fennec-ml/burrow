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

let assemble parts = written ~deepest:max_int (fun o -> add_parts o parts; if o.apart <> [] then invalid_arg "Codec: an array that is elsewhere")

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
