type t = { role : string; db : string }

let make role ~db = { role; db }
let of_any suffix = function "*" -> { role = suffix ^ "AnyDatabase"; db = "admin" } | db -> { role = suffix; db }
let read = of_any "read"
let read_write = of_any "readWrite"
let root = { role = "root"; db = "admin" }
let bson t = Bson.doc [ ("role", String t.role); ("db", String t.db) ]
let shown t = t.role ^ "@" ^ t.db

(* in the database of the user if it does not say *)
let of_bson ~db (v : Bson.t) =
  match v with
  | String role -> { role; db }
  | Document _ ->
    let field name = match Fields.text v name with Some s -> s | None -> Query.Refused.refuse 2 "RoleName must contain a field named: %s" name in
    let role = field "role" in
    { role; db = field "db" }
  | _ -> Query.Refused.refuse 2 "Role name must be either a document or string"
