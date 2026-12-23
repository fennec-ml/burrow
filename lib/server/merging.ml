open Burrow

let fields = Fields.[ ("tempUsersCollection", Text); ("tempRolesCollection", Text); ("db", Text); ("drop", Flag) ]

(* With [drop] those go that the dump does not have. *)
let merge (ask : Ask.t) from into ~of_db ~drop =
  let from_db, from = Collections.split "" from in
  let found = match Ask.existing { ask with db = from_db } from with Some (e, c) -> Engine.find e c of_db | None -> [] in
  let id doc = Option.value ~default:Bson.Null (Bson.get doc "_id") in
  let e, c = Users.kept ask into in
  Engine.together e (fun tx ->
      let instead = if drop then of_db else Bson.doc [ ("_id", Bson.doc [ ("$in", Array (List.map id found)) ]) ] in
      ignore (Engine.remove e ~tx ~multi:true c instead : int);
      List.iter (fun doc -> ignore (Engine.insert e ~tx c doc : Bson.t)) found)

let run (ask : Ask.t) =
  let text name = match Fields.text ask.cmd name with Some "" | None -> None | found -> found in
  let of_db = Bson.doc (match text "db" with Some db -> [ ("db", String db) ] | None -> []) and drop = Fields.flag ask.cmd "drop" in
  Option.iter (fun from -> merge ask from Accounts.users ~of_db ~drop) (text "tempUsersCollection");
  Option.iter (fun from -> merge ask from Accounts.roles ~of_db ~drop) (text "tempRolesCollection");
  []
