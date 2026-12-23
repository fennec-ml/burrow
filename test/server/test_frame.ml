open Support

let message op body = int32 (16 + String.length body) ^ int32 7 ^ int32 0 ^ int32 op ^ body
let command = d [ ("insert", s "c"); ("$db", s "t") ]
let body = "\000" ^ Codec.encode command
let docs = [ d [ ("x", i 1) ]; d [ ("x", i 2) ] ]

let beside =
  let data = "documents\000" ^ String.concat "" (List.map Codec.encode docs) in
  "\001" ^ int32 (4 + String.length data) ^ data

let parsed bytes = Frame.parse bytes

let joined = function
  | Frame.Bytes (bytes, from, until) -> Bytes.sub_string bytes from (until - from)
  | Memory (memory, n) -> let to_ = Bytes.create n in Burrow.Gathered.copy memory to_ 0 n; Bytes.to_string to_

let answered m parts =
  let pieces, length = Frame.reply m parts in
  let answer = String.concat "" (List.map joined pieces) in
  check_eq "as long as it says" ~show:string_of_int ~expected:length ~got:(String.length answer);
  answer
let show (m : Frame.message) = match m.command with Ok command -> Bson.to_string command | Error (code, why) -> Printf.sprintf "%d %s" code why
let same what expected m = check_eq what ~expected:(Bson.to_string expected) ~got:(show m)

let%test_unit "a command" =
  let m = parsed (message 2013 (int32 0 ^ body)) in
  same "as it was sent" command m;
  check "with its number" (m.id = 7 && (not m.old) && not m.no_reply);
  check "one that wants no answer" (parsed (message 2013 (int32 2 ^ body))).no_reply

let%test_unit "documents beside the command become part of it" =
  let other = d [ ("find", s "c"); ("$db", s "t") ] in
  let whole = Bson.Document (Bson.fields other @ [ ("documents", l docs) ]) and body = "\000" ^ Codec.encode other in
  same "after it" whole (parsed (message 2013 (int32 0 ^ body ^ beside)));
  same "before it" whole (parsed (message 2013 (int32 0 ^ beside ^ body)))

let%test_unit "but those of an insert stay beside it, as they were sent" =
  let is what sections ~cmd ~documents =
    let m = parsed (message 2013 (int32 0 ^ sections)) in
    same what cmd m;
    check_eq what ~show:(fun l -> String.concat " " (List.map (fun doc -> Bson.to_string (Codec.decode doc)) l)) ~expected:(List.map Codec.encode documents) ~got:m.documents
  in
  is "after it" (body ^ beside) ~cmd:command ~documents:docs;
  is "before it" (beside ^ body) ~cmd:command ~documents:docs;
  same "from us" command (parsed (Frame.request ~id:1 (Document (Bson.fields command @ [ ("documents", l docs) ]))));
  is "none" (body ^ "\001" ^ int32 14 ^ "documents\000") ~cmd:(Bson.Document (Bson.fields command @ [ ("documents", l []) ])) ~documents:[]

let%test_unit "the old kind of query, which some drivers begin with" =
  let old = message 2004 (int32 0 ^ "admin.$cmd\000" ^ int32 0 ^ int32 (-1) ^ Codec.encode (d [ ("isMaster", i 1) ])) in
  let m = parsed old in
  same "names its database apart" (d [ ("isMaster", i 1); ("$db", s "admin") ]) m;
  let answer = answered m [ ("ok", Value (i 1)) ] in
  check_eq "is answered in kind" ~show:string_of_int ~expected:1 ~got:(Int32.to_int (String.get_int32_le answer 12));
  check_eq "with one document" ~expected:"{ok: 1}" ~got:(Bson.to_string (fst (Codec.decode_at answer 36)))

let%test_unit "a query of the old kind that is no command" =
  let old name = parsed (message 2004 (int32 0 ^ name ^ "\000" ^ int32 0 ^ int32 (-1) ^ Codec.encode (d [ ("ping", i 1) ]))) in
  let flags name = Int32.to_int (String.get_int32_le (answered (old name) [ ("ok", Value (i 1)) ]) 16) in
  List.iter (fun name -> check name (match (old name).command with Error (code, _) -> code = Frame.no_more | Ok _ -> false)) [ "t.c"; "t"; ""; "t.$cmd.x" ];
  check_eq "is a failure" ~show:string_of_int ~expected:2 ~got:(flags "t.c");
  check_eq "and no command is, whatever it answers" ~show:string_of_int ~expected:8 ~got:(flags "t.$cmd")

let%test_unit "a reply is a message, too" =
  let answer = answered (parsed (message 2013 (int32 0 ^ body))) [ ("a", Raws [ Codec.encode (List.hd docs) ]); ("ok", Value (i 1)) ] in
  check_eq "its length" ~show:string_of_int ~expected:(String.length answer) ~got:(Frame.length (Bytes.of_string answer) 0);
  check_eq "to the question" ~show:string_of_int ~expected:7 ~got:(Int32.to_int (String.get_int32_le answer 8));
  same "what it says" (d [ ("a", l [ d [ ("x", i 1) ] ]); ("ok", i 1) ]) (parsed answer)

let%test_unit "documents that are not in the heap are sent from where they are, unless they are few" =
  let ask = parsed (message 2013 (int32 0 ^ body)) in
  List.iter
    (fun n ->
      let docs = List.init n (fun k -> Codec.encode (d [ ("_id", i k); ("t", s (String.make 300 'x')) ])) and all = Burrow.Gathered.create () in
      List.iter (fun doc -> check "taken" (Burrow.Gathered.put_text all doc ~bytes:max_int)) docs;
      let array = Burrow.Gathered.array all in
      let around batch = [ ("cursor", Codec.Parts [ ("firstBatch", batch); ("id", Value (i 0)) ]); ("a", Parts [ ("b", Value (i 1)) ]); ("ok", Value (i 1)) ] in
      check "the same as if they were" (String.equal (answered ask (around (Raws docs))) (answered ask (around (Apart array))));
      check_eq "how long that is" ~show:string_of_int ~expected:(Frame.size (around (Raws docs))) ~got:(Frame.size (around (Apart array)));
      check_eq "in pieces" ~show:Bool.to_string ~expected:(n > 100) ~got:(List.length (fst (Frame.reply ask (around (Apart array)))) > 1);
      Burrow.Gathered.give_back array)
    [ 0; 1; 90; 1200; 9000 ]

let malformed bytes = match parsed bytes with { command = Ok _; _ } -> false | { command = Error _; _ } | (exception Frame.Malformed _) -> true

let%test_unit "any part of a message, or a changed byte, is refused and never read beyond" =
  let whole = message 2013 (int32 0 ^ body ^ beside) in
  for n = 0 to String.length whole - 1 do
    let part = String.sub whole 0 n in
    check "a part" (malformed part);
    if n >= 4 then check "one that says so" (n < 16 || malformed (int32 n ^ String.sub part 4 (n - 4)) || n = 20 + String.length body)
  done;
  for at = 0 to String.length whole - 1 do
    List.iter
      (fun c ->
        let b = Bytes.of_string whole in
        Bytes.set b at c;
        ignore (malformed (Bytes.to_string b)))
      [ '\000'; '\001'; '\127'; '\255' ]
  done;
  check "an operation that is none" (malformed (message 2012 body))

(* The numbers are those of a mongod 8.3. Where there is none it closes the connection. *)
let code bytes = match parsed bytes with { command = Ok _; _ } -> 0 | { command = Error (code, _); _ } -> code | exception Frame.Malformed _ -> -1
let is what expected bytes = check_eq what ~show:string_of_int ~expected ~got:(code bytes)

(* as CRC-32C is defined, bit by bit *)
let checksum text =
  let bit sum _ = if sum land 1 = 1 then (sum lsr 1) lxor 0x82f63b78 else sum lsr 1 in
  String.fold_left (fun sum c -> List.fold_left bit (sum lxor Char.code c) (List.init 8 Fun.id)) 0xffffffff text lxor 0xffffffff

let%test_unit "a checksum" =
  check "the one that all have" (checksum "123456789" = 0xe3069283);
  let summed ?(wrong = 0) sections =
    let whole = message 2013 (int32 1 ^ sections ^ int32 0) in
    let before = String.sub whole 0 (String.length whole - 4) in
    before ^ int32 (checksum before lxor wrong)
  in
  same "is not part of the command" command (parsed (summed body));
  for n = 0 to 20 do
    let body = "\000" ^ Codec.encode (d [ ("ping", s (String.init n (fun i -> Char.chr (255 - i)))) ]) in
    is "of any length" 0 (summed body);
    is "a wrong one" (-1) (summed ~wrong:(1 lsl n) body)
  done;
  is "after what else is wrong" 40432 (summed ~wrong:1 (body ^ "\009"));
  is "without a command" 51252 (summed "");
  is "without room" 51252 (message 2013 (int32 1 ^ "\000\000"))

let%test_unit "what is wrong with a message" =
  let msg ?(flags = 0) sections = message 2013 (int32 flags ^ String.concat "" sections) in
  let longer n = String.mapi (fun i c -> if i = 1 then Char.chr (Char.code c + n) else c) in
  is "one that may have more answers" 0 (msg ~flags:0x10000 [ body ]);
  is "a flag for those who know it" (-1) (msg ~flags:4 [ body ]);
  is "no operation" (-1) (message 2012 (int32 0 ^ body));
  is "no command" 40587 (msg []);
  is "only documents" 40587 (msg [ beside ]);
  is "two commands" 40430 (msg [ body; body ]);
  is "another kind of section" 40432 (msg [ body; "\009" ]);
  is "documents twice" 40431 (msg [ body; beside; beside ]);
  is "documents in it and beside it" 40433 (msg [ "\000" ^ Codec.encode (d (Bson.fields command @ [ ("documents", l docs) ])); beside ]);
  is "a sequence that is too long" 15 (msg [ body; longer 5 beside ]);
  is "one that ends within a document" 22 (msg [ body; longer (-5) beside; body ]);
  is "a document that is too long" 22 (msg [ longer 5 body ]);
  let sequence ?(name = "documents") bytes = let data = name ^ "\000" ^ bytes in "\001" ^ int32 (4 + String.length data) ^ data in
  is "documents of two kinds" 0 (msg [ body; beside; sequence ~name:"others" (nested 1) ]);
  is "of three" (-1) (msg [ body; beside; sequence ~name:"others" (nested 1); sequence ~name:"more" (nested 1) ]);
  is "deep enough" 0 (msg [ "\000" ^ nested 200 ]);
  is "too deep" 15 (msg [ "\000" ^ nested 201 ]);
  is "deep enough, beside the command" 0 (msg [ body; sequence (nested 200) ]);
  is "too deep, beside the command" 15 (msg [ body; sequence (nested 201) ]);
  is "too deep, in a query of the old kind" 22 (message 2004 (int32 0 ^ "t.$cmd\000" ^ int32 0 ^ int32 1 ^ nested 201));
  let of_size n = "\000" ^ Codec.encode (d (Bson.fields command @ [ ("x", s (String.make (n - 38) 'x')) ])) in
  check_eq "that is its size" ~show:string_of_int ~expected:33_619_969 ~got:(String.length (of_size 33_619_968));
  is "a command of so many bytes" 0 (msg [ of_size 33_619_968 ]);
  is "of one more" 10334 (msg [ of_size 33_619_969 ]);
  is "one that only says so" 22 (msg [ "\000" ^ int32 33_619_969 ^ "\000" ]);
  let many = String.concat "" (List.init 150_000 (fun _ -> nested 0)) in
  match parsed (msg [ body; sequence many ]) with
  | { command = Ok _; documents; _ } -> check "as many as show that there are too many" (List.length documents = 100_001)
  | { command = Error (_, why); _ } -> fail why
