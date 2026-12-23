open Query

(* The logins are made by the program that opened the endpoint, and not over it. *)
let described user roles =
  Bson.doc
    [ ("_id", String ("admin." ^ user)); ("user", String user); ("db", String "admin"); ("roles", Array (List.map Role.bson roles));
      ("mechanisms", Array [ String "SCRAM-SHA-256" ]) ]

let info_fields = Fields.[ ("showCredentials", Flag); ("showCustomData", Flag); ("showPrivileges", Any); ("showAuthenticationRestrictions", Flag); ("filter", Object) ]

let info (ask : Ask.t) =
  let all = List.map (fun (l : Server.login) -> (l.user, l.roles)) ask.server.logins in
  let name (v : Bson.t) =
    match v with
    | String user -> Some (user, ask.db)
    | Document _ -> Option.map (fun user -> (user, Option.value ~default:ask.db (Fields.text v "db"))) (Fields.text v "user")
    | _ -> Refused.refuse 2 "UserName must be either a string or an object"
  in
  let wanted =
    match Bson.get ask.cmd ask.name with
    | Some (Array names) -> let names = List.filter_map name names in fun user -> List.mem (user, "admin") names
    | Some (Document [ ("forAllDBs", _) ]) -> fun _ -> true
    | Some v when Fields.whole v <> None -> fun _ -> ask.db = "admin"
    | Some v -> let name = name v in fun user -> name = Some (user, "admin")
    | None -> fun _ -> false
  in
  let mine user = Peer.may ask.peer ~write:true ~db:"admin" || ask.peer.user = Some user in
  let found = List.filter (fun (user, _) -> wanted user && mine user) all in
  Answer.values [ ("users", Array (List.map (fun (user, roles) -> described user roles) found)) ]

let roles_fields = Fields.[ ("showBuiltinRoles", Flag); ("showPrivileges", Any); ("showAuthenticationRestrictions", Flag) ]

let roles (ask : Ask.t) =
  let one role =
    Bson.doc
      ((match Role.bson role with Document fields -> fields | _ -> [])
      @ [ ("isBuiltin", Bson.Bool true); ("roles", Array []); ("inheritedRoles", Array []) ]
      @ if Fields.flag ask.cmd "showPrivileges" then [ ("privileges", Bson.Array (Role.privileges role)) ] else [])
  in
  let built_in = [ Role.Read ask.db; Read_write ask.db ] @ if ask.db = "admin" then [ Role.Root; Read "*"; Read_write "*" ] else [] in
  let named =
    match Bson.get ask.cmd ask.name with
    | Some (String name) -> List.filter (fun role -> Bson.get (Role.bson role) "role" = Some (Bson.str name)) built_in
    | _ -> if Fields.flag ask.cmd "showBuiltinRoles" then built_in else []
  in
  Answer.values [ ("roles", Array (List.map one named)) ]
