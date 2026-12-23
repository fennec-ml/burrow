open Burrow

let name = "collectionUUID"
let field = (name, Fields.Uuid)

let check (ask : Ask.t) collection said =
  match Bson.get said name with
  | Some (Binary { data; _ } as uuid) ->
    let is_it = match Ask.existing ask collection with Some (_, c) -> Engine.uuid c = data | None -> false in
    if not is_it then
      let actual = Option.fold ~none:Bson.Null ~some:Bson.str (Ask.with_uuid ask data) in
      raise (Answer.Failed
        { code = 361; why = "Collection UUID does not match that specified";
          more = [ ("db", String ask.db); (name, uuid); ("expectedCollection", String collection); ("actualCollection", actual) ] })
  | _ -> ()

let first run (ask : Ask.t) = check ask (Ask.collection ask) ask.cmd; run ask
