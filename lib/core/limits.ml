type way = Insert | Update | Upsert

let largest = 16 * 1024 * 1024
let deepest = 180
let largest_made = largest + (16 * 1024)

let too_large way size =
  match way with
  | Insert -> Refused.refuse 10334 "object to insert too large. size in bytes: %d, max size: %d" size largest
  | Update -> Refused.refuse 10334 "Resulting document after update is larger than %d" largest
  | Upsert -> Refused.refuse 10334 "Document to upsert is larger than %d" largest

let refuse way = function
  | 15 when way = Insert -> Refused.refuse 15 "cannot insert document because it exceeds %d levels of nesting" deepest
  | 15 -> Refused.refuse 15 "Document exceeds maximum nesting depth of %d" deepest
  | _ -> too_large way Codec.most_bytes

let check_asked v = ignore (Codec.length ~deepest:Codec.deepest v)

let check way doc =
  match Codec.length ~deepest ~strict:true doc with
  | n -> if n > largest then too_large way n
  | exception Refused.Refused (((15 | 10334) as code), _) -> refuse way code

let check_size way s = if String.length s > largest then too_large way (String.length s)

let encode way doc =
  match Codec.encode ~deepest doc with
  | s -> check_size way s; s
  | exception Refused.Refused (((15 | 10334) as code), _) -> refuse way code

let made_too_large size = Refused.refuse 10334 "Serializing Document failed :: caused by :: Size %d exceeds maximum %d" size largest_made
let check_made size = if size > largest_made then made_too_large size

let encode_made doc =
  match Codec.encode doc with
  | s -> check_made (String.length s); s
  | exception Refused.Refused (15, _) -> Refused.refuse 15 "cannot convert document to BSON because it exceeds the limit of %d levels of nesting" Codec.deepest
  | exception Refused.Refused (10334, _) -> made_too_large Codec.most_bytes

let%fixture refused what code f = Hunt_unit.check_raises what (function Refused.Refused (c, _) -> c = code | _ -> false) f
let%fixture one () = Bson.int 1

(* a document of so many levels, itself included *)
let%fixture levels n = List.fold_left (fun d _ -> Bson.doc [ ("a", d) ]) (Bson.doc [ ("x", one ()) ]) (List.init (n - 1) Fun.id)

let%test_unit "the levels and the bytes of what is computed" =
  ignore (encode_made (levels 200));
  refused "201 levels" 15 (fun () -> encode_made (levels 201));
  let of_size n = Bson.doc [ ("t", Bson.str (String.make (n - 13) 'x')) ] in
  Hunt_unit.check_eq "16 KB more than a document that is kept" ~show:string_of_int ~expected:16793600 ~got:(String.length (encode_made (of_size 16793600)));
  refused "one byte more" 10334 (fun () -> encode_made (of_size 16793601))
