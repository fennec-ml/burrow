open Burrow

let find server (db, collection) query =
  Option.bind (Server.find server db) (fun e -> Option.bind (Engine.collection_opt e collection) (fun c -> Engine.find_one e c query))

let write (server : Server.t) (db, collection) ~instead_of doc =
  if not server.read_only then begin
    let e = Server.get server db in
    let c = Engine.collection e collection in
    Engine.together e ~alone:true (fun tx ->
        ignore (Engine.remove e ~tx ~multi:true c instead_of : int);
        ignore (Engine.insert e ~tx c doc : Bson.t))
  end
