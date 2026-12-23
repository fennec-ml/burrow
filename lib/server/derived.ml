open Burrow
open Query

let views_of e = List.filter Engine.is_view (List.map (Engine.collection e) (Engine.collection_names e))
let views (ask : Ask.t) = Option.fold ~none:[] ~some:views_of (Ask.engine_opt ask)
let names ask = if views ask = [] then [] else [ "system.views" ]
let view ask c = Bson.Document (("_id", Bson.str (Ask.namespace ask (Engine.name c))) :: Bson.fields (Engine.options c))
let documents ask = function "system.views" -> Some (List.map (view ask) (views ask)) | _ -> None

let described (ask : Ask.t) = [ ("options", Bson.doc []); ("info", Bson.doc [ ("readOnly", Bool ask.server.read_only) ]); ("idIndex", Document (Key.description Key.id)) ]

let drop ask name =
  match (name, Ask.engine_opt ask) with
  | "system.views", Some e -> List.iter (fun c -> Engine.drop_collection e (Engine.name c)) (views_of e)
  | _ -> ()

let find ask ~vars name stages =
  let pipeline = Aggregate.compile ~vars stages in
  Option.map (fun docs -> Aggregate.run ~pace:(Ask.pace ask) ~read:(fun _ _ -> Seq.empty) pipeline (List.to_seq docs)) (documents ask name)
