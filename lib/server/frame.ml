open Burrow

exception Malformed of string

external checksum : string -> int -> int = "burrow_checksum" [@@noalloc]

type message = { id : int; command : (Bson.t, int * string) result; size : int; old : bool; no_reply : bool; goes_on : bool }

let malformed why = raise (Malformed why)
let refuse = Query.Refused.refuse
let invalid = 22
let op_msg = 2013
let op_query = 2004
let op_reply = 1
let header = 16
let int32 s at = Int32.to_int (String.get_int32_le s at)

let text s at =
  match String.index_from_opt s at '\000' with
  | Some end_ -> (String.sub s at (end_ - at), end_ + 1)
  | None -> refuse invalid "a text without an end"

(* No command takes more, and to see that there are too many one more is enough. *)
let most_beside = 100_001

let docs s first last =
  let rec go n docs at =
    if at = last || n = most_beside then List.rev docs
    else
      let () = Query.Pace.at n in
      let doc, next = Codec.decode_at s at in
      if next > last then refuse invalid "a document that leads out of its sequence";
      go (n + 1) (doc :: docs) next
  in
  go 0 [] first

let add fields (name, docs) =
  if List.mem_assoc name fields then refuse 40433 "Duplicate field between body and document sequence %s" name;
  fields @ [ (name, docs) ]

(* The bytes of a command, without what stands beside it, and how much can stand there: twice at the most, or a mongod closes the connection. *)
let largest = 33_619_968
let most_sequences = 2

let has_checksum = 1
let more_to_come = 2
let exhaust_allowed = 0x10000

(* the others of the first sixteen are for those who have to know them *)
let unknown = 0xfffc

let msg s flags =
  let has_checksum = flags land has_checksum <> 0 in
  let end_ = String.length s - if has_checksum then 4 else 0 in
  if has_checksum && end_ <= header + 4 then refuse 51252 "Invalid message size for an OpMsg containing a checksum";
  let rec sections at body beside =
    if at = end_ then (body, beside)
    else
      match s.[at] with
      | '\000' ->
        if body <> None then refuse 40430 "Multiple body sections in message";
        let size = int32 s (at + 1) in
        if size > largest && at + 1 + size <= end_ then refuse 10334 "Parsing opMsg body failed :: caused by :: Size %d exceeds maximum %d" size largest;
        let doc, next = Codec.decode_at s (at + 1) in
        sections next (Some doc) beside
      | '\001' ->
        if List.compare_length_with beside most_sequences = 0 then malformed "documents beside a command for the third time";
        let last = at + 1 + int32 s (at + 1) in
        if last <= at + 5 || last > end_ then refuse 15 "a sequence of documents that leads out of the message";
        let name, first = text s (at + 5) in
        if List.mem_assoc name beside then refuse 40431 "Duplicate document sequence: %s" name;
        sections last body ((name, Bson.Array (docs s first last)) :: beside)
      | kind -> refuse 40432 "Unknown section kind %d" (Char.code kind)
  in
  match sections (header + 4) None [] with
  | Some body, beside ->
    let fields = List.fold_left add (Bson.fields body) (List.rev beside) in
    (* a mongod says what else is wrong with a message, and closes the connection if it is only this *)
    if has_checksum && checksum s end_ <> int32 s end_ then malformed "a checksum that is not of these bytes";
    Bson.Document fields
  | None, _ -> refuse 40587 "OP_MSG messages must have a body"

(* what drivers sent until 2017 *)
let no_more = 5739101

let query s =
  let collection, at = text s (header + 4) in
  if not (String.ends_with ~suffix:".$cmd" collection) then
    refuse no_more "OP_QUERY is no longer supported. The client driver may require an upgrade. For more details see https://dochub.mongodb.org/core/legacy-opcode-removal";
  let command = Bson.fields (fst (Codec.decode_at s (at + 8))) in
  let db = match String.index_opt collection '.' with Some i -> String.sub collection 0 i | None -> collection in
  Bson.Document (if List.mem_assoc "$db" command then command else command @ [ ("$db", Bson.String db) ])

let length b at = Int32.to_int (Bytes.get_int32_le b at)

let told command =
  match command () with
  | command -> Ok command
  | exception Query.Refused.Refused (code, why) -> Error (code, why)
  | exception Codec.Malformed why -> Error (invalid, why)
  | exception Invalid_argument _ -> Error (invalid, "a message that ends too early")

let parse s =
  let size = String.length s in
  if size < header + 4 || int32 s 0 <> size then malformed "a message of another length than it says";
  let flags = int32 s header and message = { id = int32 s 4; command = Error (0, ""); size; old = false; no_reply = false; goes_on = false } in
  match int32 s 12 with
  | op when op = op_msg ->
    if flags land unknown <> 0 then malformed (Printf.sprintf "the flags %#x" flags);
    { message with command = told (fun () -> msg s flags); no_reply = flags land more_to_come <> 0; goes_on = flags land exhaust_allowed <> 0 }
  | op when op = op_query ->
    let wrong (code, why) = if code = no_more then (code, why) else (invalid, "Client Error: bad object in message: " ^ why) in
    { message with command = Result.map_error wrong (told (fun () -> query s)); old = true }
  | op -> malformed (Printf.sprintf "operation %d" op)

(* ---- writing ------------------------------------------------------------------------------------ *)

(* after the header: no flags, and a section of the first kind *)
let before_document = 5

(* flags, no cursor, from the first on, one document *)
let before_old = 20

let failed = 2l
let may_wait = 8l

type piece = Bytes of bytes * int * int | Memory of Codec.memory * int

let length_with apart until = List.fold_left (fun n (_, (array : Codec.apart)) -> n + array.size) until apart

(* the bytes up to there, and between them the arrays that belong there *)
let in_pieces bytes until apart =
  let rec go from = function
    | [] -> [ Bytes (bytes, from, until) ]
    | (at, (array : Codec.apart)) :: rest -> (Bytes (bytes, from, at) :: List.map (fun (memory, n) -> Memory (memory, n)) array.pieces) @ go at rest
  in
  go 0 apart

let in_one pieces length =
  let whole = Bytes.create length in
  let add at = function
    | Bytes (bytes, from, until) -> Bytes.blit bytes from whole at (until - from); at + until - from
    | Memory (memory, n) -> Gathered.copy memory whole at n; at + n
  in
  ignore (List.fold_left add 0 pieces);
  whole

let whole parts =
  let bytes, until, apart = Codec.assemble_after 0 parts in
  Bytes.unsafe_to_string (in_one (in_pieces bytes until apart) (length_with apart until))

(* It is less work to copy so much than to send it in pieces. *)
let little = 32 * 1024

let message ~op ~id ~to_ ~before ?(also = ignore) parts =
  let bytes, until, apart = Codec.assemble_after (header + before) parts in
  let length = length_with apart until in
  Bytes.fill bytes header before '\000';
  List.iteri (fun i n -> Bytes.set_int32_le bytes (4 * i) (Int32.of_int n)) [ length; id; to_; op ];
  also bytes;
  let pieces = in_pieces bytes until apart in
  ((if apart <> [] && length <= little then [ Bytes (in_one pieces length, 0, length) ] else pieces), length)

(* each answers the one before it *)
let reply m ?(nth = 0) ?(more = false) parts =
  let id = nth + 1 and to_ = if nth = 0 then m.id else nth in
  if m.old then
    let also bytes =
      Bytes.set_int32_le bytes header (match m.command with Error (code, _) when code = no_more -> failed | _ -> may_wait);
      Bytes.set_int32_le bytes (header + before_old - 4) 1l
    in
    message ~op:op_reply ~id ~to_ ~before:before_old ~also parts
  else message ~op:op_msg ~id ~to_ ~before:before_document ~also:(fun bytes -> if more then Bytes.set_int32_le bytes header (Int32.of_int more_to_come)) parts

let size parts = let _, until, apart = Codec.assemble_after (header + before_document) parts in length_with apart until

let request ~id command =
  let pieces, length = message ~op:op_msg ~id ~to_:0 ~before:before_document (List.map (fun (name, v) -> (name, Codec.Value v)) (Bson.fields command)) in
  Bytes.unsafe_to_string (in_one pieces length)
