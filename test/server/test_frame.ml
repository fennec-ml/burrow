open Support

let int32 n = let b = Bytes.create 4 in Bytes.set_int32_le b 0 (Int32.of_int n); Bytes.to_string b
let message op body = int32 (16 + String.length body) ^ int32 7 ^ int32 0 ^ int32 op ^ body
let command = d [ ("insert", s "c"); ("$db", s "t") ]
let body = "\000" ^ Codec.encode command
let docs = [ d [ ("x", i 1) ]; d [ ("x", i 2) ] ]

let beside =
  let data = "documents\000" ^ String.concat "" (List.map Codec.encode docs) in
  "\001" ^ int32 (4 + String.length data) ^ data

let parsed bytes = Frame.parse bytes
let answered m parts = let bytes, length = Frame.reply m parts in Bytes.sub_string bytes 0 length
let show (m : Frame.message) = Bson.to_string m.command
let same what expected m = check_eq what ~expected:(Bson.to_string expected) ~got:(show m)

let%test_unit "a command" =
  let m = parsed (message 2013 (int32 0 ^ body)) in
  same "as it was sent" command m;
  check "with its number" (m.id = 7 && (not m.old) && not m.no_reply);
  check "one that wants no answer" (parsed (message 2013 (int32 2 ^ body))).no_reply

let%test_unit "documents beside the command become part of it" =
  let whole = Bson.Document (Bson.fields command @ [ ("documents", l docs) ]) in
  same "after it" whole (parsed (message 2013 (int32 0 ^ body ^ beside)));
  same "before it" whole (parsed (message 2013 (int32 0 ^ beside ^ body)));
  same "with a checksum" whole (parsed (message 2013 (int32 1 ^ body ^ beside ^ "\001\002\003\004")))

let%test_unit "the old kind of query, which some drivers begin with" =
  let old = message 2004 (int32 0 ^ "admin.$cmd\000" ^ int32 0 ^ int32 (-1) ^ Codec.encode (d [ ("isMaster", i 1) ])) in
  let m = parsed old in
  same "names its database apart" (d [ ("isMaster", i 1); ("$db", s "admin") ]) m;
  let answer = answered m [ ("ok", Value (i 1)) ] in
  check_eq "is answered in kind" ~show:string_of_int ~expected:1 ~got:(Int32.to_int (String.get_int32_le answer 12));
  check_eq "with one document" ~expected:"{ok: 1}" ~got:(Bson.to_string (fst (Codec.decode_at answer 36)))

let%test_unit "a reply is a message, too" =
  let answer = answered (parsed (message 2013 (int32 0 ^ body))) [ ("a", Raws [ Codec.encode (List.hd docs) ]); ("ok", Value (i 1)) ] in
  check_eq "its length" ~show:string_of_int ~expected:(String.length answer) ~got:(Frame.length (Bytes.of_string answer) 0);
  check_eq "to the question" ~show:string_of_int ~expected:7 ~got:(Int32.to_int (String.get_int32_le answer 8));
  same "what it says" (d [ ("a", l [ d [ ("x", i 1) ] ]); ("ok", i 1) ]) (parsed answer)

let malformed bytes = match parsed bytes with _ -> false | exception Frame.Malformed _ -> true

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
  check "an operation that is none" (malformed (message 2012 body));
  check "no command" (malformed (message 2013 (int32 0)))

let () = exit (run ())
