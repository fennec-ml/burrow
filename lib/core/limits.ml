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

let encode_made doc =
  let too_large n = Refused.refuse 10334 "Serializing Document failed :: caused by :: Size %d exceeds maximum %d" n largest_made in
  match Codec.encode doc with
  | s -> if String.length s > largest_made then too_large (String.length s) else s
  | exception Refused.Refused (15, _) -> Refused.refuse 15 "cannot convert document to BSON because it exceeds the limit of %d levels of nesting" Codec.deepest
  | exception Refused.Refused (10334, _) -> too_large Codec.most_bytes
