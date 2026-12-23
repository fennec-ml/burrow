exception Malformed of string

type message = { id : int; command : Bson.t; size : int; old : bool; no_reply : bool; goes_on : bool }

let malformed why = raise (Malformed why)
let op_msg = 2013
let op_query = 2004
let op_reply = 1
let header = 16
let int32 s at = Int32.to_int (String.get_int32_le s at)

let text s at =
  match String.index_from_opt s at '\000' with
  | Some end_ -> (String.sub s at (end_ - at), end_ + 1)
  | None -> malformed "a text without an end"

let has_checksum = 1
let more_to_come = 2
let exhaust_allowed = 0x10000

let msg s =
  let is flag = int32 s header land flag <> 0 in
  let checksum = is has_checksum in
  let end_ = String.length s - if checksum then 4 else 0 in
  let rec sections at command beside =
    if at >= end_ then (command, beside)
    else
      match s.[at] with
      | '\000' ->
        let doc, next = Codec.decode_at s (at + 1) in
        sections next (Some doc) beside
      | '\001' ->
        let last = at + 1 + int32 s (at + 1) in
        if last <= at + 5 || last > end_ then malformed "a sequence of documents with a wrong length";
        let name, first = text s (at + 5) in
        let rec docs at = if at >= last then [] else let doc, next = Codec.decode_at s at in doc :: docs next in
        sections last command ((name, Bson.Array (docs first)) :: beside)
      | _ -> malformed "an unknown kind of section"
  in
  match sections (header + 4) None [] with
  | Some (Document fields), beside ->
    { id = int32 s 4; command = Document (fields @ List.rev beside); size = String.length s; old = false; no_reply = is more_to_come; goes_on = is exhaust_allowed }
  | _ -> malformed "a message without a command"

let query s =
  let collection, at = text s (header + 4) in
  let command = Bson.fields (fst (Codec.decode_at s (at + 8))) in
  let db = match String.index_opt collection '.' with Some i -> String.sub collection 0 i | None -> collection in
  let command = if List.mem_assoc "$db" command then command else command @ [ ("$db", Bson.String db) ] in
  { id = int32 s 4; command = Document command; size = String.length s; old = true; no_reply = false; goes_on = false }

let length s = if String.length s < 4 then malformed "a message without a length" else int32 s 0

let parse s =
  match
    if String.length s < header || length s <> String.length s then malformed "a message of another length than it says";
    match int32 s 12 with
    | op when op = op_msg -> msg s
    | op when op = op_query -> query s
    | op -> malformed (Printf.sprintf "operation %d" op)
  with
  | m -> m
  | exception Invalid_argument _ -> malformed "a message that ends too early"
  | exception Codec.Malformed why -> malformed why

(* ---- writing ------------------------------------------------------------------------------------ *)

(* after the header: no flags, and a section of the first kind *)
let before_document = 5

(* no flags, no cursor, from the first on, one document *)
let before_old = 20

let message ~op ~id ~to_ ~before parts =
  let bytes, length = Codec.assemble_after (header + before) parts in
  Bytes.fill bytes header before '\000';
  List.iteri (fun i n -> Bytes.set_int32_le bytes (4 * i) (Int32.of_int n)) [ length; id; to_; op ];
  (bytes, length)

(* each answers the one before it *)
let reply m ?(nth = 0) ?(more = false) parts =
  let id = nth + 1 and to_ = if nth = 0 then m.id else nth in
  if m.old then begin
    let bytes, length = message ~op:op_reply ~id ~to_ ~before:before_old parts in
    Bytes.set_int32_le bytes (header + before_old - 4) 1l;
    (bytes, length)
  end
  else begin
    let bytes, length = message ~op:op_msg ~id ~to_ ~before:before_document parts in
    if more then Bytes.set_int32_le bytes header (Int32.of_int more_to_come);
    (bytes, length)
  end

let request ~id command =
  let bytes, length = message ~op:op_msg ~id ~to_:0 ~before:before_document (List.map (fun (name, v) -> (name, Codec.Value v)) (Bson.fields command)) in
  Bytes.sub_string bytes 0 length
