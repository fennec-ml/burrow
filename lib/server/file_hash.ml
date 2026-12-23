open Burrow
open Query
module Md5 = Digestif.MD5

let chunks (ask : Ask.t) =
  match Bson.get ask.cmd "root" with
  | None | Some (String "") -> "fs.chunks"
  | Some (String root) -> root ^ ".chunks"
  | Some _ -> Refused.refuse 73 "'root' must be of type String"

(* the hash so far, and the number of the chunk that has to come now *)
let add (md5, n) chunk =
  if Option.bind (Bson.get chunk "n") Bson.as_float <> Some (float_of_int n) then Refused.refuse 10040 "chunks out of order";
  match Bson.get chunk "data" with
  | Some (Binary { data; _ }) -> (Md5.feed_string md5 data, n + 1)
  | Some other -> Refused.refuse 50849 "the data of a chunk must be of type BinData, and this is of type %s" (Schema.type_name other)
  | None -> Refused.refuse 50848 "chunk %d has no data" n

let has_index c = List.exists (fun (spec : Key.spec) -> match spec.keys with Document (("files_id", _) :: _) -> true | _ -> false) (Engine.indexes c)

let of_chunks (ask : Ask.t) e c =
  Ask.no_view ask c;
  if not (has_index c) then Refused.refuse 291 "%s needs an index of files_id and n" (Ask.namespace ask (Engine.name c));
  let file = Bson.doc [ ("$eq", Option.value ~default:Bson.Null (Bson.get ask.cmd ask.name)) ] in
  let cursor = Engine.cursor e ~sort:(Bson.doc [ ("n", Int 1) ]) c (Bson.doc [ ("files_id", file); ("n", Bson.doc [ ("$gte", Int 0) ]) ]) in
  let rec go so_far =
    match Engine.next_encoded ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) cursor ~docs:1000 ~bytes:Batches.most_bytes with
    | [] -> so_far
    | found -> go (List.fold_left add so_far (List.map Codec.decode found))
  in
  Batches.during "filemd5 command" (fun () -> go (Md5.empty, 0))

let run (ask : Ask.t) =
  if Fields.flag ask.cmd "partialOk" then Ask.refuse_option "partialOk";
  let md5, n = Option.fold ~none:(Md5.empty, 0) ~some:(fun (e, c) -> of_chunks ask e c) (Ask.existing ask (chunks ask)) in
  Answer.values [ ("numChunks", Int n); ("md5", String (Md5.to_hex (Md5.get md5))) ]
