open Query

(* MongoDB splits before a document is as large as it can be, for there may be more around it. *)
let most = (16 * 1024 * 1024) + 8192
let largest = (16 * 1024 * 1024) + 16384

let size_of (name, part) =
  let size =
    match part with
    | Codec.Value v -> Codec.length v
    | Raw doc -> String.length doc
    | Apart { size; _ } -> size + 5
    | (Raws _ | Parts _) as part -> String.length (Codec.assemble [ ("", part) ])
  in
  2 + String.length name + size

let size fields = List.fold_left (fun n field -> n + size_of field) 5 fields
let are_needed fields = size fields > most

let of_event ~id fields =
  let head n ~of_ = Answer.values [ ("_id", id n); ("splitEvent", Bson.doc [ ("fragment", Int (n + 1)); ("of", Int of_) ]) ] in
  let room = most - size (head 0 ~of_:0) in
  let add parts field =
    let more = size_of field in
    if more > room then Refused.refuse 7182500 "Splitting change event failed: fragment size %d is greater than maximum allowed fragment size %d" (most - room + more) most;
    match parts with
    | (used, part) :: rest when used + more <= room -> (used + more, field :: part) :: rest
    | parts -> (more, [ field ]) :: parts
  in
  let by_size = List.stable_sort (fun a b -> compare (size_of a) (size_of b)) (List.remove_assoc "_id" fields) in
  let parts = List.rev (List.fold_left add [] by_size) in
  List.mapi (fun n (_, part) -> head n ~of_:(List.length parts) @ List.rev part) parts

let check_whole event =
  let size = String.length event in
  if size > largest then Refused.refuse 10334 "Serializing Document failed :: caused by :: Size %d exceeds maximum %d" size largest
