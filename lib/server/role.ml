type t = Read of string | Read_write of string | Root

let on db granted = granted = "*" || granted = db

let allows ~write ~db = function
  | Root -> true
  | Read_write granted -> on db granted
  | Read granted -> (not write) && on db granted

let bson role : Bson.t =
  let any suffix = function "*" -> (suffix ^ "AnyDatabase", "admin") | db -> (suffix, db) in
  let name, db = match role with Root -> ("root", "admin") | Read db -> any "read" db | Read_write db -> any "readWrite" db in
  Bson.doc [ ("role", String name); ("db", String db) ]

let reads = [ "changeStream"; "collStats"; "dbStats"; "find"; "killCursors"; "listCollections"; "listIndexes" ]
let writes = [ "collMod"; "createCollection"; "createIndex"; "dropCollection"; "dropIndex"; "insert"; "remove"; "renameCollectionSameDB"; "update" ]

let privileges role =
  let db, actions = match role with Root -> ("*", reads @ writes) | Read_write db -> (db, reads @ writes) | Read db -> (db, reads) in
  let resource = Bson.doc [ ("db", String (if db = "*" then "" else db)); ("collection", String "") ] in
  [ Bson.doc [ ("resource", resource); ("actions", Array (List.map Bson.str actions)) ] ]
