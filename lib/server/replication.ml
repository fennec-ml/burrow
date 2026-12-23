let pull client ~db ?(limit = 1000) () ~after =
  match Client.run client ~db [ ("burrowOplog", Int 1); ("after", Bson.int after); ("limit", Bson.int limit) ] with
  | answer -> Some (List.map (fun entry -> Burrow.Oplog.decode (Codec.encode entry)) (Option.value ~default:[] (Bson.get_list answer "entries")))
  | exception Query.Refused.Refused (286, _) -> None
