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
