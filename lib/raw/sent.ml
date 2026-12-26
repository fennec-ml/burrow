(** Documents that came from elsewhere, encoded. Most of them can be kept byte by byte, and nobody has to read them.

    {[
      match Sent.arranged document with
      | "" -> Engine.insert db people (Codec.decode document)
      | bytes -> (* these are what a collection keeps *)
    ]}

    That is so if {!Burrow_core.Codec.encode} would write the same for what {!Burrow_core.Codec.decode} reads. Whatever the bytes are, none beyond them is read. *)

external end_of : string -> int -> int = "burrow_sent_end_of" [@@noalloc]
(** Where the document ends that begins there, if it is such a one. 0 if it is another one or none, which {!Burrow_core.Codec} has to say. *)

external arranged : string -> string = "burrow_sent_arranged"

let%fixture all_that_is_usual () : (string * Bson.t) list =
  [ ("a", Int 1); ("b", Int64 5L); ("c", Float 1.5); ("d", String "Köln"); ("e", Bool true); ("f", Null); ("g", Date 5L); ("h", Object_id (String.make 24 'a'));
    ("i", Decimal128 "9999999999999999999999999999999999"); ("j", Decimal128 "-1.50"); ("k", Array (List.init 120 (fun n -> Bson.Int n))); ("l", Bson.doc [ ("m", Array []); ("n", Bson.doc []) ]);
    ("o", Binary { subtype = 0; data = "\000\001" }); ("p", Timestamp { t = 1; i = 1 }); ("q", Bson.doc [ ("r", Timestamp { t = 0; i = 0 }) ]); ("s", Min_key); ("t", Code "f()") ]

let%test_unit "whose bytes can stay" =
  let id = ("_id", Bson.Int 7) in
  let in_front = Codec.encode (Bson.doc (id :: (all_that_is_usual ()))) in
  Hunt_unit.check "it is the same string" (arranged in_front == in_front);
  Hunt_unit.check "the _id comes to the front" (arranged (Codec.encode (Bson.doc ((all_that_is_usual ()) @ [ id ]))) = in_front);
  let goes what fields = Hunt_unit.check what (arranged (Codec.encode (Bson.doc fields)) = "") in
  goes "without one" (all_that_is_usual ());
  goes "with two" [ id; ("a", Int 1); id ];
  goes "with a time that is not known yet" [ id; ("at", Timestamp { t = 0; i = 0 }) ]

(* the elements of an array have their places for names, but nobody makes sure of that *)
let%test_unit "an array with other names" =
  let encoded = Codec.encode (Bson.doc [ ("_id", Bson.Int 1); ("a", Array [ Int 5; Int 6 ]) ]) in
  let other = String.concat "9" (String.split_on_char '1' encoded) in
  Hunt_unit.check "is not the same" (encoded <> other);
  Hunt_unit.check "it is written anew" (arranged other = "" && end_of other 0 = 0 && arranged encoded = encoded)

(** The document as a collection keeps it, with the [_id] in front, which is the same string if it is there. Empty if it has no [_id] or two, if it has an empty
    timestamp, which stands for the time, or if it is not such a one. *)
