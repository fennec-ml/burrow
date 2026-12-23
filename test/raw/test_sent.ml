(* A document that is kept as it was sent is one that Codec would write just so, whatever somebody sends. *)
open Support

let written read = match Codec.encode (read ()) with s -> Some s | exception (Codec.Malformed _ | Refused.Refused _ | Invalid_argument _) -> None
let shown = function Some s -> String.escaped s | None -> "none"

let judged encoded =
  let is what got read = if got <> "" then check_eq what ~show:shown ~expected:(written read) ~got:(Some got) in
  is "with the _id in front" (Sent.arranged encoded) (fun () -> Query.Id.first (Codec.decode encoded));
  is "where it ends" (String.sub encoded 0 (Sent.end_of encoded 0)) (fun () -> fst (Codec.decode_at encoded 0))

let with_id (doc : Bson.t) =
  let fields = Bson.fields doc and id = ("_id", Random_bson.value 1) in
  let at = Random.int (List.length fields + 1) in
  d (List.filteri (fun i _ -> i < at) fields @ (id :: List.filteri (fun i _ -> i >= at) fields))

let changed encoded =
  let b = Bytes.of_string encoded in
  for _ = 0 to Random.int 2 do Bytes.set b (Random.int (Bytes.length b)) (Random_bson.pick [ '\000'; '\001'; '\002'; '\003'; '\004'; '\005'; '\006'; '0'; '\255' ]) done;
  Bytes.to_string b

let%test_unit "any document, and what is left of it when some bytes are others" =
  let kept = ref 0 in
  for _ = 1 to 20_000 do
    match Codec.encode (with_id (Random_bson.document 3)) with
    | exception Refused.Refused _ -> ()
    | encoded ->
      if Sent.arranged encoded <> "" then incr kept;
      judged encoded;
      judged (changed encoded);
      judged (String.sub encoded 0 (Random.int (String.length encoded)))
  done;
  check "many are kept" (!kept > 5_000)

let all_that_is_usual : (string * Bson.t) list =
  [ ("a", Int 1); ("b", Int64 5L); ("c", Float 1.5); ("d", String "Köln"); ("e", Bool true); ("f", Null); ("g", Date 5L); ("h", Object_id (String.make 24 'a'));
    ("i", Decimal128 "9999999999999999999999999999999999"); ("j", Decimal128 "-1.50"); ("k", Array (List.init 120 (fun n -> Bson.Int n))); ("l", d [ ("m", Array []); ("n", d []) ]);
    ("o", Binary { subtype = 0; data = "\000\001" }); ("p", Timestamp { t = 1; i = 1 }); ("q", d [ ("r", Timestamp { t = 0; i = 0 }) ]); ("s", Min_key); ("t", Code "f()") ]

let%test_unit "whose bytes can stay" =
  let id = ("_id", Bson.Int 7) in
  let in_front = Codec.encode (d (id :: all_that_is_usual)) in
  check "it is the same string" (Sent.arranged in_front == in_front);
  check "the _id comes to the front" (Sent.arranged (Codec.encode (d (all_that_is_usual @ [ id ]))) = in_front);
  let goes what fields = check what (Sent.arranged (Codec.encode (d fields)) = "") in
  goes "without one" all_that_is_usual;
  goes "with two" [ id; ("a", Int 1); id ];
  goes "with a time that is not known yet" [ id; ("at", Timestamp { t = 0; i = 0 }) ]

(* the elements of an array have their places for names, but nobody makes sure of that *)
let%test_unit "an array with other names" =
  let encoded = Codec.encode (d [ ("_id", Bson.Int 1); ("a", Array [ Int 5; Int 6 ]) ]) in
  let other = String.concat "9" (String.split_on_char '1' encoded) in
  check "is not the same" (encoded <> other);
  check "it is written anew" (Sent.arranged other = "" && Sent.end_of other 0 = 0 && Sent.arranged encoded = encoded)
