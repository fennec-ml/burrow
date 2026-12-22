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
