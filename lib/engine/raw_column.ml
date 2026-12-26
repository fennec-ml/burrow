exception Unknown

(* ---- numbers of 128 bits, for texts and the like are numbers here as well ---------------------------------- *)

type wide = { high : int64; low : int64 }

let zero = { high = 0L; low = 0L }

let add a b =
  let low = Int64.add a.low b.low in
  { low; high = Int64.add (Int64.add a.high b.high) (if Int64.unsigned_compare low a.low < 0 then 1L else 0L) }

let shifted v n =
  if n = 0 then { high = 0L; low = v }
  else if n >= 64 then { high = Int64.shift_left v (n - 64); low = 0L }
  else { high = Int64.shift_right_logical v (64 - n); low = Int64.shift_left v n }

(* The lowest bit is the sign: 1, 2, 3 and 4 are -1, 1, -2 and 2. *)
let signed { high; low } =
  let half = { high = Int64.shift_right_logical high 1; low = Int64.logor (Int64.shift_right_logical low 1) (Int64.shift_left high 63) } in
  if Int64.logand low 1L = 0L then half else { high = Int64.lognot half.high; low = Int64.lognot half.low }

(* ---- blocks ------------------------------------------------------------------------------------------------- *)

type step = Missing | By of wide

let ones bits = Int64.pred (Int64.shift_left 1L bits)
let part block from bits = Int64.logand (Int64.shift_right_logical block from) (ones bits)

(* so many numbers of so many bits, of which the last ones say how often it is to be doubled, or taken times sixteen *)
let numbers block ~from n ~bits ~doubled ~by =
  let number k =
    let all = part block (from + (k * bits)) bits in
    if all = ones bits then Missing else By (shifted (Int64.shift_right_logical all doubled) (by * Int64.to_int (Int64.logand all (ones doubled))))
  in
  List.init n number

let in_a_block = [| 0; 60; 30; 20; 15; 12; 10; 8; 7; 6; 5; 4; 3; 2; 1 |]

let steps block ~last =
  match (Int64.to_int (part block 0 4), Int64.to_int (part block 4 4)) with
  | 0, _ -> raise Unknown
  | 15, n -> List.init (120 * (n + 1)) (fun _ -> last)
  | ((7 | 8) as kind), 0 -> numbers block ~from:8 in_a_block.(kind) ~bits:kind ~doubled:0 ~by:0
  | 7, n when n <= 9 -> let n = 10 - n in numbers block ~from:8 n ~bits:(56 / n) ~doubled:4 ~by:1
  | 8, n when n <= 7 -> let n = 8 - n in numbers block ~from:8 n ~bits:(56 / n) ~doubled:4 ~by:4
  | 8, n when n <= 13 -> let n = 14 - n in numbers block ~from:8 n ~bits:(56 / n) ~doubled:5 ~by:4
  | (7 | 8), _ -> raise Unknown
  | kind, _ -> let n = in_a_block.(kind) in numbers block ~from:4 n ~bits:(60 / n) ~doubled:0 ~by:0

(* ---- values as numbers ---------------------------------------------------------------------------------------- *)

(* the bytes of an ObjectId, the lowest first; the others say who made it, and are the same *)
let of_id = [| 11; 3; 10; 2; 9; 1; 0 |]

let little_endian bytes =
  let padded = bytes ^ String.make (16 - String.length bytes) '\000' in
  { low = String.get_int64_le padded 0; high = String.get_int64_le padded 8 }

let bytes_of { high; low } =
  let b = Bytes.create 16 in
  Bytes.set_int64_le b 0 low;
  Bytes.set_int64_le b 8 high;
  Bytes.unsafe_to_string b

let reversed s = let n = String.length s in String.init n (fun i -> s.[n - 1 - i])
let most_letters = 16

(* A text is the number that its bytes are, from the first to the last. One that is longer or begins with a zero has none, and counts as nothing. *)
let of_text s = if String.length s > most_letters || String.starts_with ~prefix:"\000" s then zero else little_endian (reversed s)
let to_text v =
  let bytes = reversed (bytes_of v) in
  let rec first i = if i < 16 && bytes.[i] = '\000' then first (i + 1) else i in
  let from = first 0 in
  String.sub bytes from (16 - from)

let whole n = { high = 0L; low = n }
let scales = [| nan; 1.; 10.; 100.; 1e4; 1e8 |]

(* a value of so many bytes, as it is in a document *)
let decoded tag bytes =
  let b = Buffer.create (String.length bytes + 8) in
  Buffer.add_int32_le b (Int32.of_int (String.length bytes + 7));
  Buffer.add_char b tag;
  Buffer.add_char b '\000';
  Buffer.add_string b bytes;
  Buffer.add_char b '\000';
  match Codec.decode (Buffer.contents b) with Document [ (_, v) ] -> v | _ | (exception Codec.Malformed _) -> raise Unknown

(* [scale] is for a [Float]: which decimal places it has, or that its bits are the number *)
let number ~scale (v : Bson.t) =
  match v with
  | Int n -> whole (Int64.of_int n)
  | Int64 n | Date n -> whole n
  | Bool b -> whole (if b then 1L else 0L)
  | Float f -> whole (if scale = 0 then Int64.bits_of_float f else Int64.of_float (Float.round (f *. scales.(scale))))
  | Timestamp { t; i } -> whole (Int64.logor (Int64.shift_left (Int64.of_int t) 32) (Int64.of_int i))
  | Object_id id -> let bytes = Codec.object_id_bytes id in little_endian (String.init 7 (fun i -> bytes.[of_id.(i)]))
  | String s | Code s | Symbol s -> of_text s
  | Binary { data; _ } when String.length data <= 16 -> little_endian data
  | _ -> zero

let value ~scale (like : Bson.t) v : Bson.t =
  match like with
  | Int _ -> Int (Int64.to_int v.low)
  | Int64 _ -> Int64 v.low
  | Date _ -> Date v.low
  | Bool _ -> Bool (v.low <> 0L)
  | Float _ -> Float (if scale = 0 then Int64.float_of_bits v.low else Int64.to_float v.low /. scales.(scale))
  | Timestamp _ -> Timestamp { t = Int64.to_int (Int64.shift_right_logical v.low 32); i = Int64.to_int (Int64.logand v.low 0xffffffffL) }
  | Object_id id ->
    let bytes = Bytes.of_string (Codec.object_id_bytes id) and changed = bytes_of v in
    Array.iteri (fun i at -> Bytes.set bytes at changed.[i]) of_id;
    decoded '\007' (Bytes.unsafe_to_string bytes)
  | String _ -> String (to_text v)
  | Code _ -> Code (to_text v)
  | Symbol _ -> Symbol (to_text v)
  | Binary { subtype; data } -> Binary { subtype; data = String.sub (bytes_of v) 0 (String.length data) }
  | Decimal128 _ -> decoded '\019' (bytes_of v)
  | _ -> raise Unknown

(* ---- one value after the other ---------------------------------------------------------------------------------- *)

type input = { data : string; mutable at : int }

(* The last value, and as a number. Where time goes on evenly the blocks have by how much the difference has changed: [by] is the last one. *)
type stream = { mutable last : Bson.t; mutable number : wide; mutable by : int64; mutable scale : int; mutable step : step; mutable left : step list }

let taken input n =
  if n < 0 || n > String.length input.data - input.at then raise Unknown;
  let s = String.sub input.data input.at n in
  input.at <- input.at + n;
  s

let peek input = if input.at < String.length input.data then Char.code input.data.[input.at] else raise Unknown
let byte input = let b = peek input in input.at <- input.at + 1; b

(* so long is what lies there of a type *)
let length input tag =
  let said more = if input.at + 4 > String.length input.data then raise Unknown else Int32.to_int (String.get_int32_le input.data input.at) + more in
  let behind_zero at = match String.index_from_opt input.data at '\000' with Some i -> i + 1 | None -> raise Unknown in
  match tag with
  | 0x01 | 0x09 | 0x11 | 0x12 -> 8
  | 0x02 | 0x0d | 0x0e -> said 4
  | 0x03 | 0x04 | 0x0f -> said 0
  | 0x05 -> said 5
  | 0x07 -> 12
  | 0x08 -> 1
  | 0x06 | 0x0a | 0x7f | 0xff -> 0
  | 0x0b -> behind_zero (behind_zero input.at) - input.at
  | 0x0c -> said 16
  | 0x10 -> 4
  | 0x13 -> 16
  | _ -> raise Unknown

let stream v = { last = v; number = number ~scale:0 v; by = 0L; scale = 0; step = By zero; left = [] }

let begin_with s input tag =
  if byte input <> 0 then raise Unknown;
  let bytes = taken input (length input tag) in
  let v = decoded (Char.chr tag) bytes in
  s.last <- v;
  s.number <- (match v with Decimal128 _ -> little_endian bytes | _ -> number ~scale:0 v);
  s.by <- 0L;
  s.step <- By zero

let read_blocks s input control =
  s.scale <- (match control lsr 4 with 8 -> 0 | n -> n - 8);
  (match s.last with Float _ -> s.number <- number ~scale:s.scale s.last | _ -> ());
  let block _ =
    let some = steps (String.get_int64_le (taken input 8) 0) ~last:s.step in
    s.step <- List.nth some (List.length some - 1);
    some
  in
  s.left <- List.concat (List.init ((control land 15) + 1) block)

let follow s step =
  match (step, s.last) with
  | Missing, _ -> None
  | By n, (Date _ | Timestamp _ | Object_id _) ->
    s.by <- Int64.add s.by (signed n).low;
    s.number <- add s.number (whole s.by);
    if s.by <> 0L then s.last <- value ~scale:0 s.last s.number;
    Some s.last
  | By n, _ ->
    if n <> zero then begin s.number <- add s.number (signed n); s.last <- value ~scale:s.scale s.last s.number end;
    Some s.last

(* [None] at the end *)
let rec next s input =
  match s.left with
  | step :: left -> s.left <- left; Some (follow s step)
  | [] -> (
    match byte input with
    | 0 -> None
    | control when control >= 0x80 && control < 0xe0 -> read_blocks s input control; next s input
    | tag -> begin_with s input tag; Some (Some s.last))

(* ---- objects, whose fields have a stream each ------------------------------------------------------------------------ *)

type node = Leaf of stream | Empty of Bson.t | Object of (string * node) list | Elements of node list

let rec node (v : Bson.t) =
  match v with
  | Document [] | Array [] -> Empty v
  | Document fields -> Object (List.map (fun (name, v) -> (name, node v)) fields)
  | Array l -> Elements (List.map node l)
  | v -> Leaf (stream v)

let rec has_a_stream = function
  | Leaf _ -> true
  | Empty _ -> false
  | Object nodes -> List.exists (fun (_, node) -> has_a_stream node) nodes
  | Elements nodes -> List.exists has_a_stream nodes

exception Over

(* what is there of it in the next measurement: an empty one always, or this kind of block ends *)
let rec value_of input = function
  | Leaf s -> ( match next s input with Some v -> v | None -> raise Over)
  | Empty v -> Some v
  | Object nodes -> (
    match List.filter_map (fun (name, node) -> Option.map (fun v -> (name, v)) (value_of input node)) nodes with
    | [] -> None
    | fields -> Some (Bson.Document fields))
  | Elements nodes -> ( match List.filter_map (value_of input) nodes with [] -> None | l -> Some (Bson.Array l))

(* ---- all ----------------------------------------------------------------------------------------------------------------- *)

let read ~most data =
  let input = { data; at = 0 } and s = stream Null in
  let rec go n all =
    if n > most then raise Unknown;
    Query.Pace.at n;
    match if s.left = [] then peek input else 0 with
    | (0xf1 | 0xf2) as kind ->
      input.at <- input.at + 1;
      let first, stop = try Codec.decode_at data input.at with Codec.Malformed _ -> raise Unknown in
      input.at <- stop;
      let node = node (if kind = 0xf1 then first else Array (List.map snd (Bson.fields first))) in
      if not (has_a_stream node) then raise Unknown;
      of_objects node n all
    | _ -> ( match next s input with Some v -> go (n + 1) (v :: all) | None -> List.rev all)
  and of_objects node n all =
    if n > most then raise Unknown;
    Query.Pace.at n;
    match value_of input node with
    | v -> Option.iter (fun v -> s.last <- v) v; of_objects node (n + 1) (v :: all)
    | exception Over -> go n all
  in
  go 0 []

let%fixture bytes hex = String.init (String.length hex / 2) (fun i -> Char.chr (int_of_string ("0x" ^ String.sub hex (2 * i) 2)))

(* A value, and behind it a block of each form that there is: its lowest four bits, and for 7 and 8 the next four. With what was put in, a dot being
   none. *)
let%fixture blocks =
  [
    ("1", "120005000000000000008041211848040291c000",
     {|5 5 5 . 5 . 5 5 5 5 . 5 5 5 5 5 . . 5 5 5 5 5 5 . 5 5 . 5 5 5 . 5 5 5 5 5 5 . 5 5 5 5 5 5 . 5 5 5 . 5 5 . 5 5 5 5 5 5 . .|});
    ("2", "1200010000000000000080626c687868e8686800", {|1 2 1 1 . 2 1 1 2 3 2 2 3 . 2 2 3 4 3 3 4 5 . 5 6 7 6 6 7 8 7|});
    ("3", "1200ffffffffffffffff8093245f92244992e400",
     {|-1 -2 -3 -4 -5 . -7 -8 -9 -10 -11 -12 -13 -14 -15 -16 -17 -18 -19 -20 .|});
    ("4", "1200040000000000000080848888888888888800", {|4 8 12 16 20 24 28 32 36 40 44 48 52 56 60 64|});
    ("5", "02001100000062636465666768696a6b6c6d6e6f70610080454173e02010042000",
     "bcdefghijklmnopa bcdefghijklmnopk bcdefghijklmnopk bcdefghijklmnopd bcdefghijklmnopk bcdefghijklmnopk \
      bcdefghijklmnopg bcdefghijklmnopk bcdefghijklmnopk bcdefghijklmnopj bcdefghijklmnopk bcdefghijklmnopk bcdefghijklmnopm");
    ("6", "1200afffffffffffffff80f634cf933ccbf22400", {|-81 -89 -96 -104 -112 -117 -125 -131 -137 -145 -150|});
    ("7.0", "1200400000000000000080070804e20f41201000", {|64 68 72 76 . 84 88 92 96|});
    ("7.1", "1200200000000000000080179665599665591600", {|32 64 96 128 160 192 224 256 288 320|});
    ("7.2", "120000070000000000008027d9ec7ff7d7e7b300", {|1792 3072 4352 . 7424 . 11008 12800 14080|});
    ("7.3", "120000e00900000000008037ef9edeffcf9ede00", {|647168 876544 950272 1056768 . 1253376 1327104 1433600|});
    ("7.4", "120000005a000000000080478f1f3f7efcf83f00", {|5898240 6291456 6684672 7077888 7471104 7864320 .|});
    ("7.5", "02001100000062636465666768696a6b6c6d6e6170710080578f02000000000000",
     {|bcdefghijklmnapq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq|});
    ("7.6", "02001100000062636465666768696a6b6c6d6e6b707100806700000000003c0200",
     {|bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnmpq|});
    ("7.7", "02001100000062636465666768696a6b6c6d6e6b707100807700000000f0200000",
     {|bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnkpq bcdefghijklmnspq|});
    ("7.8", "02001100000062636465666768696a6b6c616e6f70710080870f00800200000000",
     {|bcdefghijklanopq bcdefghijklknopq bcdefghijklknopq|});
    ("7.9", "120000000000e0b79e0b80970f0000e499c80200", {|837308753438048256 1639626305236369408|});
    ("8.0", "12000c0300000000000080087878784858786800", {|780 840 900 960 996 1040 1100 1152|});
    ("8.1", "1200000000000000000280184e4e4e4e4e4e4e00",
     "144115188075855872 288230376151711744 432345564227567616 576460752303423488 \
      720575940379279360 864691128455135232 1008806316530991104 1152921504606846976");
    ("8.2", "0200110000006263646566676869676b6c6d6e6f70710080288e00000000c00900",
     {|bcdefghigklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghimklmnopq|});
    ("8.3", "0200110000006263646566676869616b6c6d6e6f70710080384e01000000000000",
     {|bcdefghiaklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq bcdefghikklmnopq|});
    ("8.4", "02001100000062636465666768696a6b6c6d6b6f707100804800000000005c0000",
     {|bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmsopq|});
    ("8.5", "020011000000626364656667686a6a6b6c6d6e6f70710080580f020000f0400000",
     {|bcdefghjjklmnopq bcdefghkjklmnopq bcdefghkjklmnopq bcdefghmjklmnopq|});
    ("8.6", "02001100000062636465666468696a6b6c6d6e6f70710080680f00000e00000000",
     {|bcdefdhijklmnopq bcdefkhijklmnopq bcdefkhijklmnopq|});
    ("8.7", "0200110000006263646566674b2f642166236e6f707100807848c940c940a70300", {|bcdefgK/d!f#nopq bcdefghijklmnopq|});
    ("8.8", "02001100000067636465666768696a6b6c6d6e6f70710080881e01000000c01300",
     {|gcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq mcdefghijklmnopq|});
    ("8.9", "02001100000061636465666768696a6b6c6d6e6f70710080989e02000000000000",
     {|acdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq|});
    ("8.10", "02001100000062636465216768696a6b6c6d6e6f70710080a85611000000000000",
     {|bcde!ghijklmnopq bcdefghijklmnopq bcdefghijklmnopq bcdefghijklmnopq bcdefghijklmnopq|});
    ("8.11", "0200110000006a636465666768696a6b6c6d6e6f70710080b85e000000e0090000",
     {|jcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq mcdefghijklmnopq|});
    ("8.12", "02001100000061636465666768696a6b6c6d6e6f70710080c89e02000000000000",
     {|acdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq|});
    ("8.13", "02001100000062636465666768696a6b6c6d6e6f70710080d8d8f7c10000000000", {|bcdefghijklmnopq bflDfghijklmnopq|});
    ("9", "120060060000000000008009ceffc081030e3800", {|1632 1744 . 1968 2080 2192 2304|});
    ("10", "02001100000062636465666768696a6b6c6d6e6f6b7100800a00ff078000f01f00",
     {|bcdefghijklmnokq bcdefghijklmnokq bcdefghijklmnogq bcdefghijklmnokq bcdefghijklmnokq bcdefghijklmnojq|});
    ("11", "0200110000006b636465666768696a6b6c6d6e6f707100800b0000000000000000",
     {|kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq kcdefghijklmnopq|});
    ("12", "02001100000062636465666768696a6b6c6d6b6f707100800c0000000000000000",
     {|bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq bcdefghijklmkopq|});
    ("13", "02001100000062636465666768696a6b6c6d616f707100800d0000400100000000",
     {|bcdefghijklmaopq bcdefghijklmkopq bcdefghijklmkopq|});
    ("14", "0200110000006b636465666768696a6b6c6d6e6f707100800e0000000000000000", {|kcdefghijklmnopq kcdefghijklmnopq|});
  ]

let%fixture show l = String.concat " " (List.map (Option.fold ~none:"." ~some:Bson.to_string) l)
let%fixture same () = List.equal (Option.equal Bson.same)
let%fixture read_of_raw_column ?(most = 1000) hex = read ~most (bytes hex)
let%fixture is what expected hex = Hunt_unit.check_eq what ~show ~equal:(same ()) ~expected ~got:(read_of_raw_column hex)

let%test_unit "every form of a block" =
  let value hex word : Bson.t option =
    if word = "." then None else Some (if String.starts_with ~prefix:"02" hex then String word else Int64 (Int64.of_string word))
  in
  List.iter (fun (form, hex, values) -> is form (List.map (value hex) (String.split_on_char ' ' values)) hex) blocks

(* 0 to 399, of which most are in a block that only says how often the last step comes again *)
let%fixture even = "10000000000083a2aaaaaaaaaaaaaa2f0000000000000007028140201008042e0000000000000000"

let%test_unit "a step that comes again and again" =
  is "all of them" (List.init 400 (fun n -> Some (Bson.int n))) even;
  let refused = match read_of_raw_column ~most:399 even with _ -> false | exception Unknown -> true in
  Hunt_unit.check "but no more than are allowed" refused

(* the reading of an object whose fields have their blocks in turns, and of one that is no more *)
let%fixture objects = "f11b00000010790001000000037a000c000000107700010000000000800e00000000000000800e000000000000000000"

let%test_unit "an object" = is "field by field" [ Some (Bson.doc [ ("y", Bson.int 1); ("z", Bson.doc [ ("w", Bson.int 1) ]) ]) ] objects

(* It comes from outside: whatever is in it, the answer are values, or that it is not known. *)
let%test_unit "what is damaged [budget 900ms: each byte of a column]" =
  let columns = List.map bytes (even :: objects :: List.map (fun (_, hex, _) -> hex) blocks) in
  let harmless what data =
    match read ~most:1000 data with
    | values -> if List.length values > 1000 then Hunt_unit.fail (Printf.sprintf "%s: %d values" what (List.length values))
    | exception Unknown -> ()
    | exception e -> Hunt_unit.fail (Printf.sprintf "%s of %S: %s" what data (Printexc.to_string e))
  in
  let damage data =
    for at = 0 to String.length data - 1 do
      harmless "the beginning" (String.sub data 0 at);
      List.iter (fun c -> harmless "another byte" (String.mapi (fun i was -> if i = at then c else was) data)) (List.init 256 Char.chr)
    done
  in
  List.iter damage columns
