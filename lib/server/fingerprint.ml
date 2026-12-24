open Burrow
module Md5 = Digestif.MD5

let add md5 text = Md5.feed_string md5 text
let of_texts texts = Md5.to_hex (Md5.get (List.fold_left add Md5.empty texts))

(* as the documents lie, which is in the order of their _id, or in a capped collection in that in which they came *)
let of_collection (ask : Ask.t) e tx c =
  let cursor = Engine.cursor e ~tx c (Bson.Document []) in
  let rec go md5 =
    match Engine.next_encoded ~tx ~pace:(Ask.pace ask) cursor ~docs:1000 ~bytes:Batches.most_bytes with
    | [] -> Md5.to_hex (Md5.get md5)
    | documents -> go (List.fold_left add md5 documents)
  in
  go Md5.empty

(* All collections as they were at one moment, whatever comes or goes meanwhile. *)
let stored ask e ~is_wanted =
  let tx = Engine.begin_txn ~snapshot:true e in
  let all () = List.filter_map (Engine.collection_opt e ~tx) (Engine.collection_names ~tx e) in
  let has_one c = is_wanted (Engine.name c) && Engine.name c <> Kind.profile && not (Engine.is_view c) in
  let hashes () = List.map (fun c -> (c, of_collection ask e tx c)) (List.filter has_one (all ())) in
  Fun.protect hashes ~finally:(fun () -> Engine.abort_txn e tx)

let run (ask : Ask.t) =
  let start = Unix.gettimeofday () in
  (* What is in [local] is of this server alone. *)
  let is_wanted name = ask.db <> "local" && match Fields.list ask.cmd "collections" with [] -> true | names -> List.mem (Bson.String name) names in
  let stored = Option.fold ~none:[] ~some:(stored ask ~is_wanted) (Ask.engine_opt ask) in
  let derived name = (name, of_texts (List.map Codec.encode (List.of_seq (Derived.documents ask name [])))) in
  let hashes = List.map (fun (c, hash) -> (Engine.name c, hash)) stored @ List.map derived (List.filter is_wanted (Derived.names ask)) in
  let hashes = List.sort (fun (a, _) (b, _) -> String.compare a b) hashes in
  let capped (c, _) = match Engine.kind c with Capped _ -> Some (Bson.String (Engine.name c)) | _ -> None in
  let uuid (c, _) = (Engine.name c, Bson.Binary { subtype = 4; data = Engine.uuid c }) in
  Answer.values
    [ ("host", String (Status.host ask)); ("collections", Document (List.map (fun (name, hash) -> (name, Bson.String hash)) hashes));
      ("capped", Array (List.filter_map capped stored)); ("uuids", Document (List.map uuid stored)); ("md5", String (of_texts (List.map snd hashes)));
      ("timeMillis", Int (int_of_float ((Unix.gettimeofday () -. start) *. 1000.))) ]
