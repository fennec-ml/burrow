open Burrow

exception Malformed of string

external checksum : string -> int -> int = "burrow_checksum" [@@noalloc]

type message = {
  id : int;
  command : (Bson.t, int * string) result;
  documents : string list;
  size : int;
  old : bool;
  no_reply : bool;
  goes_on : bool;
}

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

let sequence s first last read =
  let rec go n docs at =
    if at = last || n = most_beside then List.rev docs
    else
      let () = Query.Pace.at n in
      let doc, next = read s at in
      if next > last then refuse invalid "a document that leads out of its sequence";
      go (n + 1) (doc :: docs) next
  in
  go 0 [] first

(* as it is, once it is sure that it is one *)
let encoded_at s at =
  let next = match Sent.end_of s at with 0 -> snd (Codec.decode_at s at) | next -> next in
  (String.sub s at (next - at), next)

(* Those that are to be inserted are mostly kept as they are, and nobody has to read them. *)
type beside = Read of Bson.t list | Encoded of string list

let documents_beside name s first last = if name = "documents" then Encoded (sequence s first last encoded_at) else Read (sequence s first last Codec.decode_at)

let whole_command body beside =
  let is_insert = match body with ("insert", _) :: _ -> true | _ -> false in
  let add (fields, documents) (name, docs) =
    if List.mem_assoc name fields then refuse 40433 "Duplicate field between body and document sequence %s" name;
    match docs with
    | Encoded docs when is_insert && docs <> [] -> (fields, docs)
    | Encoded docs -> (fields @ [ (name, Bson.Array (List.map Codec.decode docs)) ], documents)
    | Read docs -> (fields @ [ (name, Bson.Array docs) ], documents)
  in
  let fields, documents = List.fold_left add (body, []) beside in
  (Bson.Document fields, documents)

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
        sections last body ((name, documents_beside name s first last) :: beside)
      | kind -> refuse 40432 "Unknown section kind %d" (Char.code kind)
  in
  match sections (header + 4) None [] with
  | Some body, beside ->
    let command = whole_command (Bson.fields body) (List.rev beside) in
    (* a mongod says what else is wrong with a message, and closes the connection if it is only this *)
    if has_checksum && checksum s end_ <> int32 s end_ then malformed "a checksum that is not of these bytes";
    command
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
  let flags = int32 s header in
  let message = { id = int32 s 4; command = Error (0, ""); documents = []; size; old = false; no_reply = false; goes_on = false } in
  match int32 s 12 with
  | op when op = op_msg ->
    if flags land unknown <> 0 then malformed (Printf.sprintf "the flags %#x" flags);
    let message = { message with no_reply = flags land more_to_come <> 0; goes_on = flags land exhaust_allowed <> 0 } in
    (match told (fun () -> msg s flags) with
     | Ok (command, documents) -> { message with command = Ok command; documents }
     | Error _ as wrong -> { message with command = wrong })
  | op when op = op_query ->
    let wrong (code, why) = if code = no_more then (code, why) else (invalid, "Client Error: bad object in message: " ^ why) in
    { message with command = Result.map_error wrong (told (fun () -> query s)); old = true }
  | op -> malformed (Printf.sprintf "operation %d" op)

let%fixture int32_of_frame n = let b = Bytes.create 4 in Bytes.set_int32_le b 0 (Int32.of_int n); Bytes.to_string b
let%fixture message_of_frame op body = int32_of_frame (16 + String.length body) ^ int32_of_frame 7 ^ int32_of_frame 0 ^ int32_of_frame op ^ body
let%fixture command () = Bson.doc [ ("insert", Bson.str "c"); ("$db", Bson.str "t") ]
let%fixture body () = "\000" ^ Codec.encode (command ())
let%fixture parsed bytes = parse bytes
let%fixture docs () = [ Bson.doc [ ("x", Bson.int 1) ]; Bson.doc [ ("x", Bson.int 2) ] ]

let%fixture beside () =
  let data = "documents\000" ^ String.concat "" (List.map Codec.encode (docs ())) in
  "\001" ^ int32_of_frame (4 + String.length data) ^ data

let%fixture malformed_of_frame bytes = match parsed bytes with { command = Ok _; _ } -> false | { command = Error _; _ } | (exception Malformed _) -> true

let%test_unit "any part of a message, or a changed byte, is refused and never read beyond" =
  let whole = message_of_frame 2013 (int32_of_frame 0 ^ (body ()) ^ (beside ())) in
  for n = 0 to String.length whole - 1 do
    let part = String.sub whole 0 n in
    Hunt_unit.check "a part" (malformed_of_frame part);
    if n >= 4 then Hunt_unit.check "one that says so" (n < 16 || malformed_of_frame (int32_of_frame n ^ String.sub part 4 (n - 4)) || n = 20 + String.length (body ()))
  done;
  for at = 0 to String.length whole - 1 do
    List.iter
      (fun c ->
        let b = Bytes.of_string whole in
        Bytes.set b at c;
        ignore (malformed_of_frame (Bytes.to_string b)))
      [ '\000'; '\001'; '\127'; '\255' ]
  done;
  Hunt_unit.check "an operation that is none" (malformed_of_frame (message_of_frame 2012 (body ())))

(* The numbers are those of a mongod 8.3. Where there is none it closes the connection. *)
let%fixture code bytes = match parsed bytes with { command = Ok _; _ } -> 0 | { command = Error (code, _); _ } -> code | exception Malformed _ -> -1

let%fixture is what expected bytes = Hunt_unit.check_eq what ~show:string_of_int ~expected ~got:(code bytes)
let%fixture nested n = String.concat "" (List.init n (fun k -> int32_of_frame (5 + (8 * (n - k))) ^ "\003a\000")) ^ int32_of_frame 5 ^ String.make (n + 1) '\000'

let%test_unit "what is wrong with a message [budget 500ms: messages as large as they may be]" =
  let msg ?(flags = 0) sections = message_of_frame 2013 (int32_of_frame flags ^ String.concat "" sections) in
  let longer n = String.mapi (fun i c -> if i = 1 then Char.chr (Char.code c + n) else c) in
  is "one that may have more answers" 0 (msg ~flags:0x10000 [ body () ]);
  is "a flag for those who know it" (-1) (msg ~flags:4 [ body () ]);
  is "no operation" (-1) (message_of_frame 2012 (int32_of_frame 0 ^ (body ())));
  is "no command" 40587 (msg []);
  is "only documents" 40587 (msg [ beside () ]);
  is "two commands" 40430 (msg [ body (); body () ]);
  is "another kind of section" 40432 (msg [ body (); "\009" ]);
  is "documents twice" 40431 (msg [ body (); beside (); beside () ]);
  is "documents in it and beside it" 40433 (msg [ "\000" ^ Codec.encode (Bson.doc (Bson.fields (command ()) @ [ ("documents", Bson.array (docs ())) ])); beside () ]);
  is "a sequence that is too long" 15 (msg [ body (); longer 5 (beside ()) ]);
  is "one that ends within a document" 22 (msg [ body (); longer (-5) (beside ()); body () ]);
  is "a document that is too long" 22 (msg [ longer 5 (body ()) ]);
  let sequence ?(name = "documents") bytes = let data = name ^ "\000" ^ bytes in "\001" ^ int32_of_frame (4 + String.length data) ^ data in
  is "documents of two kinds" 0 (msg [ body (); beside (); sequence ~name:"others" (nested 1) ]);
  is "of three" (-1) (msg [ body (); beside (); sequence ~name:"others" (nested 1); sequence ~name:"more" (nested 1) ]);
  is "deep enough" 0 (msg [ "\000" ^ nested 200 ]);
  is "too deep" 15 (msg [ "\000" ^ nested 201 ]);
  is "deep enough, beside the command" 0 (msg [ body (); sequence (nested 200) ]);
  is "too deep, beside the command" 15 (msg [ body (); sequence (nested 201) ]);
  is "too deep, in a query of the old kind" 22 (message_of_frame 2004 (int32_of_frame 0 ^ "t.$cmd\000" ^ int32_of_frame 0 ^ int32_of_frame 1 ^ nested 201));
  let of_size n = "\000" ^ Codec.encode (Bson.doc (Bson.fields (command ()) @ [ ("x", Bson.str (String.make (n - 38) 'x')) ])) in
  Hunt_unit.check_eq "that is its size" ~show:string_of_int ~expected:33_619_969 ~got:(String.length (of_size 33_619_968));
  is "a command of so many bytes" 0 (msg [ of_size 33_619_968 ]);
  is "of one more" 10334 (msg [ of_size 33_619_969 ]);
  is "one that only says so" 22 (msg [ "\000" ^ int32_of_frame 33_619_969 ^ "\000" ]);
  let many = String.concat "" (List.init 150_000 (fun _ -> nested 0)) in
  match parsed (msg [ body (); sequence many ]) with
  | { command = Ok _; documents; _ } -> Hunt_unit.check "as many as show that there are too many" (List.length documents = 100_001)
  | { command = Error (_, why); _ } -> Hunt_unit.fail why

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

let%fixture show (m : message) = match m.command with Ok command -> Bson.to_string command | Error (code, why) -> Printf.sprintf "%d %s" code why
let%fixture same what expected m = Hunt_unit.check_eq what ~expected:(Bson.to_string expected) ~got:(show m)

let%test_unit "a command" =
  let m = parsed (message_of_frame 2013 (int32_of_frame 0 ^ (body ()))) in
  same "as it was sent" (command ()) m;
  Hunt_unit.check "with its number" (m.id = 7 && (not m.old) && not m.no_reply);
  Hunt_unit.check "one that wants no answer" (parsed (message_of_frame 2013 (int32_of_frame 2 ^ (body ())))).no_reply

let%test_unit "documents beside the command become part of it" =
  let other = Bson.doc [ ("find", Bson.str "c"); ("$db", Bson.str "t") ] in
  let whole = Bson.Document (Bson.fields other @ [ ("documents", Bson.array (docs ())) ]) and body = "\000" ^ Codec.encode other in
  same "after it" whole (parsed (message_of_frame 2013 (int32_of_frame 0 ^ body ^ (beside ()))));
  same "before it" whole (parsed (message_of_frame 2013 (int32_of_frame 0 ^ (beside ()) ^ body)))

(* as CRC-32C is defined, bit by bit *)
let%fixture checksum_of_frame text =
  let bit sum _ = if sum land 1 = 1 then (sum lsr 1) lxor 0x82f63b78 else sum lsr 1 in
  String.fold_left (fun sum c -> List.fold_left bit (sum lxor Char.code c) (List.init 8 Fun.id)) 0xffffffff text lxor 0xffffffff

let%test_unit "a checksum" =
  Hunt_unit.check "the one that all have" (checksum_of_frame "123456789" = 0xe3069283);
  let summed ?(wrong = 0) sections =
    let whole = message_of_frame 2013 (int32_of_frame 1 ^ sections ^ int32_of_frame 0) in
    let before = String.sub whole 0 (String.length whole - 4) in
    before ^ int32_of_frame (checksum_of_frame before lxor wrong)
  in
  same "is not part of the command" (command ()) (parsed (summed (body ())));
  for n = 0 to 20 do
    let body = "\000" ^ Codec.encode (Bson.doc [ ("ping", Bson.str (String.init n (fun i -> Char.chr (255 - i)))) ]) in
    is "of any length" 0 (summed body);
    is "a wrong one" (-1) (summed ~wrong:(1 lsl n) body)
  done;
  is "after what else is wrong" 40432 (summed ~wrong:1 ((body ()) ^ "\009"));
  is "without a command" 51252 (summed "");
  is "without room" 51252 (message_of_frame 2013 (int32_of_frame 1 ^ "\000\000"))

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

let%fixture joined = function
  | Bytes (bytes, from, until) -> Bytes.sub_string bytes from (until - from)
  | Memory (memory, n) -> let to_ = Bytes.create n in Burrow.Gathered.copy memory to_ 0 n; Bytes.to_string to_

let%fixture answered m parts =
  let pieces, length = reply m parts in
  let answer = String.concat "" (List.map joined pieces) in
  Hunt_unit.check_eq "as long as it says" ~show:string_of_int ~expected:length ~got:(String.length answer);
  answer

let%test_unit "the old kind of query, which some drivers begin with" =
  let old = message_of_frame 2004 (int32_of_frame 0 ^ "admin.$cmd\000" ^ int32_of_frame 0 ^ int32_of_frame (-1) ^ Codec.encode (Bson.doc [ ("isMaster", Bson.int 1) ])) in
  let m = parsed old in
  same "names its database apart" (Bson.doc [ ("isMaster", Bson.int 1); ("$db", Bson.str "admin") ]) m;
  let answer = answered m [ ("ok", Value (Bson.int 1)) ] in
  Hunt_unit.check_eq "is answered in kind" ~show:string_of_int ~expected:1 ~got:(Int32.to_int (String.get_int32_le answer 12));
  Hunt_unit.check_eq "with one document" ~expected:"{ok: 1}" ~got:(Bson.to_string (fst (Codec.decode_at answer 36)))

let%test_unit "a query of the old kind that is no command" =
  let old name = parsed (message_of_frame 2004 (int32_of_frame 0 ^ name ^ "\000" ^ int32_of_frame 0 ^ int32_of_frame (-1) ^ Codec.encode (Bson.doc [ ("ping", Bson.int 1) ]))) in
  let flags name = Int32.to_int (String.get_int32_le (answered (old name) [ ("ok", Value (Bson.int 1)) ]) 16) in
  List.iter (fun name -> Hunt_unit.check name (match (old name).command with Error (code, _) -> code = no_more | Ok _ -> false)) [ "t.c"; "t"; ""; "t.$cmd.x" ];
  Hunt_unit.check_eq "is a failure" ~show:string_of_int ~expected:2 ~got:(flags "t.c");
  Hunt_unit.check_eq "and no command is, whatever it answers" ~show:string_of_int ~expected:8 ~got:(flags "t.$cmd")

let%test_unit "a reply is a message, too" =
  let answer = answered (parsed (message_of_frame 2013 (int32_of_frame 0 ^ (body ())))) [ ("a", Raws [ Codec.encode (List.hd (docs ())) ]); ("ok", Value (Bson.int 1)) ] in
  Hunt_unit.check_eq "its length" ~show:string_of_int ~expected:(String.length answer) ~got:(length (Bytes.of_string answer) 0);
  Hunt_unit.check_eq "to the question" ~show:string_of_int ~expected:7 ~got:(Int32.to_int (String.get_int32_le answer 8));
  same "what it says" (Bson.doc [ ("a", Bson.array [ Bson.doc [ ("x", Bson.int 1) ] ]); ("ok", Bson.int 1) ]) (parsed answer)

let size parts = let _, until, apart = Codec.assemble_after (header + before_document) parts in length_with apart until

let%test_unit "documents that are not in the heap are sent from where they are, unless they are few" =
  let ask = parsed (message_of_frame 2013 (int32_of_frame 0 ^ (body ()))) in
  List.iter
    (fun n ->
      let docs = List.init n (fun k -> Codec.encode (Bson.doc [ ("_id", Bson.int k); ("t", Bson.str (String.make 300 'x')) ])) and all = Burrow.Gathered.create () in
      List.iter (fun doc -> Hunt_unit.check "taken" (Burrow.Gathered.put_text all doc ~bytes:max_int)) docs;
      let array = Burrow.Gathered.array all in
      let around batch = [ ("cursor", Codec.Parts [ ("firstBatch", batch); ("id", Value (Bson.int 0)) ]); ("a", Parts [ ("b", Value (Bson.int 1)) ]); ("ok", Value (Bson.int 1)) ] in
      Hunt_unit.check "the same as if they were" (String.equal (answered ask (around (Raws docs))) (answered ask (around (Apart array))));
      Hunt_unit.check_eq "how long that is" ~show:string_of_int ~expected:(size (around (Raws docs))) ~got:(size (around (Apart array)));
      Hunt_unit.check_eq "in pieces" ~show:Bool.to_string ~expected:(n > 100) ~got:(List.length (fst (reply ask (around (Apart array)))) > 1);
      Burrow.Gathered.give_back array)
    [ 0; 1; 90; 1200; 9000 ]

(* the documents of an insert come beside it, as from every driver *)
let request ~id command =
  let is_beside (name, (v : Bson.t)) =
    name = "documents" && match v with Array docs -> docs <> [] && List.for_all (function Bson.Document _ -> true | _ -> false) docs | _ -> false
  in
  let beside, fields = match Bson.fields command with ("insert", _) :: _ as fields -> List.partition is_beside fields | fields -> ([], fields) in
  let sequence =
    match beside with
    | [ (name, Array docs) ] ->
      let docs = String.concat "" ((name ^ "\000") :: List.map Codec.encode docs) and head = Bytes.make 5 '\001' in
      Bytes.set_int32_le head 1 (Int32.of_int (4 + String.length docs));
      Bytes.to_string head ^ docs
    | _ -> ""
  in
  let pieces, length = message ~op:op_msg ~id ~to_:0 ~before:before_document (List.map (fun (name, v) -> (name, Codec.Value v)) fields) in
  let whole = in_one pieces length in
  Bytes.set_int32_le whole 0 (Int32.of_int (length + String.length sequence));
  Bytes.unsafe_to_string whole ^ sequence

let%test_unit "but those of an insert stay beside it, as they were sent" =
  let is what sections ~cmd ~documents =
    let m = parsed (message_of_frame 2013 (int32_of_frame 0 ^ sections)) in
    same what cmd m;
    Hunt_unit.check_eq what ~show:(fun l -> String.concat " " (List.map (fun doc -> Bson.to_string (Codec.decode doc)) l)) ~expected:(List.map Codec.encode documents) ~got:m.documents
  in
  is "after it" ((body ()) ^ (beside ())) ~cmd:(command ()) ~documents:(docs ());
  is "before it" ((beside ()) ^ (body ())) ~cmd:(command ()) ~documents:(docs ());
  same "from us" (command ()) (parsed (request ~id:1 (Document (Bson.fields (command ()) @ [ ("documents", Bson.array (docs ())) ]))));
  is "none" ((body ()) ^ "\001" ^ int32_of_frame 14 ^ "documents\000") ~cmd:(Bson.Document (Bson.fields (command ()) @ [ ("documents", Bson.array []) ])) ~documents:[]
