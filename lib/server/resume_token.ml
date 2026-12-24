open Burrow
open Query

type event = { index : int; uuid : string; ends : bool; fragment : int option }
type t = { time : Clock.time; event : event option }

let of_entry ?fragment (e : Oplog.entry) ~ends = { time = e.time; event = Some { index = Oplog.nth e; uuid = e.uuid; ends; fragment } }

(* ---- in the way that MongoDB writes the keys of an index ------------------------------------------- *)

(* The byte before a value says of which kind it is, in the order in which they sort. *)
let timestamp = '\x82'
let zero = '\x29'
let no = '\x6E'
let yes = '\x6F'
let null = '\x14'
let binary = '\x5A'
let object_ = '\x46'
let the_end = '\x04'

(* a number has as many bytes as it needs, of which that before it says how many, and half of it is counted *)
let add_number b n =
  let rec add n = if n = 0 then "" else add (n lsr 8) ^ String.make 1 (Char.chr (n land 255)) in
  let bytes = add (2 * n) in
  Buffer.add_char b (Char.chr (Char.code zero + if n = 0 then 0 else 1 + String.length bytes));
  Buffer.add_string b bytes

let version = 2
let of_an_event = 128

let add_event b e =
  add_number b of_an_event;
  add_number b e.index;
  Buffer.add_char b (if e.ends then yes else no);
  if e.uuid = "" then Buffer.add_char b null else begin Buffer.add_char b binary; Buffer.add_string b "\x10\x04"; Buffer.add_string b e.uuid end;
  (* the document that MongoDB has there is empty *)
  Option.iter (fun n -> Buffer.add_char b object_; Buffer.add_char b '\000'; add_number b n) e.fragment

let encode t =
  let b = Buffer.create 48 and seconds, number = Clock.parts t.time in
  Buffer.add_char b timestamp;
  Buffer.add_int32_be b (Int32.of_int seconds);
  Buffer.add_int32_be b (Int32.of_int number);
  add_number b version;
  (match t.event with
   | Some e -> add_event b e
   | None -> List.iter (Buffer.add_char b) [ zero; zero; no; null ]);
  Buffer.add_char b the_end;
  Buffer.contents b

let digits = "0123456789ABCDEF"

(* every event has one *)
let hex s =
  let written = Bytes.create (2 * String.length s) in
  String.iteri (fun i c -> Bytes.set written (2 * i) digits.[Char.code c lsr 4]; Bytes.set written ((2 * i) + 1) digits.[Char.code c land 15]) s;
  Bytes.unsafe_to_string written

let to_bson t = Bson.doc [ ("_data", String (hex (encode t))) ]

(* ---- and back ----------------------------------------------------------------------------------------- *)

let bytes_of_hex data =
  let digit c = match c with '0' .. '9' -> Char.code c - 48 | 'a' .. 'f' -> Char.code c - 87 | 'A' .. 'F' -> Char.code c - 55 | _ -> -1 in
  let n = String.length data in
  if n mod 2 = 1 || String.exists (fun c -> digit c < 0) data then Refused.refuse 9 "resume token string was not a valid hex string";
  String.init (n / 2) (fun i -> Char.chr ((16 * digit data.[2 * i]) + digit data.[(2 * i) + 1]))

type reader = { bytes : string; mutable at : int }

let take r n =
  if r.at + n > String.length r.bytes then Refused.refuse 15 "Invalid advance (%d) past end of buffer[0] at offset: 0" n;
  let s = String.sub r.bytes r.at n in
  r.at <- r.at + n;
  s

let unknown c = Refused.refuse 50811 "KeyString format error: Unknown type: %d" (Char.code c)
let kind r = (take r 1).[0]
let unsigned s = String.fold_left (fun n c -> (n lsl 8) lor Char.code c) 0 s

let number r =
  let c = kind r in
  let length = Char.code c - Char.code zero - 1 in
  if c = zero then 0 else if length < 1 || length > 7 then unknown c else unsigned (take r length) / 2

let uuid r =
  match kind r with
  | c when c = binary ->
    let length = Char.code (take r 1).[0] in
    ignore (take r 1);
    take r length
  | c when c = null || c = the_end -> ""
  | c -> unknown c

(* One of another server has more in that document. Its event is not in this log, whatever part of it that was. *)
let fragment r = if r.at + 2 < String.length r.bytes && take r 2 = "\x46\x00" then Some (number r) else None

let decode bytes =
  let r = { bytes; at = 0 } in
  (match kind r with c when c = timestamp -> () | c -> unknown c);
  let time = take r 8 in
  let time = Clock.make (unsigned (String.sub time 0 4)) (unsigned (String.sub time 4 4)) in
  ignore (number r);
  if number r <> of_an_event then { time; event = None }
  else
    let index = number r in
    let ends = match kind r with c when c = yes -> true | c when c = no -> false | c -> unknown c in
    let uuid = uuid r in
    { time; event = Some { index; uuid; ends; fragment = fragment r } }

let of_bson token =
  match Bson.get token "_data" with
  | Some (String "") -> Refused.refuse 40649 "invalid empty resume token"
  | Some (String data) -> decode (bytes_of_hex data)
  | _ -> Refused.refuse 40647 "Bad resume token: _data of missing or of wrong type. Expected string, got %s" (Message.closely token)
