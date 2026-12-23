open Burrow
open Query

let named (ask : Ask.t) = Role.make (Users.name_asked ask) ~db:ask.db
let id (r : Role.t) = Accounts.id ~db:r.db r.role
let privileges_named (ask : Ask.t) = List.map Privilege.of_bson (Fields.list ask.cmd "privileges")
let not_built_in r = if Built_in.is r then Refused.refuse 2 "%s is a built-in role and cannot be modified" (Role.shown r)
let not_found r = Refused.refuse 31 "Role %s not found" (Role.shown r)

(* ---- what can be given to a role --------------------------------------------------------------------------- *)

(* one of a database reaches no further than that; those of admin reach everywhere *)
let stays_within (r : Role.t) privileges roles =
  let within (p : Privilege.t) = match p.resource with Collections { db; _ } -> db = r.db | Cluster | Everything -> false in
  if r.db <> Accounts.home then begin
    if not (List.for_all within privileges) then
      Refused.refuse 49 "Roles on the '%s' database cannot be granted privileges that target other databases or the cluster" r.db;
    if not (List.for_all (fun (other : Role.t) -> other.db = r.db) roles) then
      Refused.refuse 49 "Roles on the '%s' database cannot be granted roles from other databases" r.db
  end

let can_have (ask : Ask.t) r roles =
  let accounts = ask.server.accounts in
  let one other =
    if other = r then Refused.refuse 49 "Cannot grant role %s to itself." (Role.shown r);
    if not (Accounts.there_is accounts other) then Refused.refuse 31 "Cannot grant roles to '%s': Could not find role: %s" (Role.shown r) (Role.shown other);
    if List.mem r (Accounts.inherited accounts [ other ]) then Refused.refuse 49 "Granting roles to %s would introduce a cycle in the role graph" (Role.shown r)
  in
  List.iter one roles

(* ---- making and changing ------------------------------------------------------------------------------------- *)

let resource_fields = Fields.(make [ ("db", Text); ("collection", Text); ("system_buckets", Text); ("cluster", Truth); ("anyResource", Truth) ])
let privilege_fields = Fields.(make ~needed:[ "resource"; "actions" ] [ ("resource", Part resource_fields); ("actions", Each Text) ])
let fields name = Fields.[ (name, Text); ("privileges", Each (Part privilege_fields)); ("roles", List); ("authenticationRestrictions", List) ]
let create_fields = fields "createRole"
let update_fields = fields "updateRole"
let bson_of_privileges privileges = Bson.Array (List.map Privilege.bson (Privilege.merge privileges))
let bson_of_roles roles = Bson.Array (List.map Role.bson roles)

let create (ask : Ask.t) =
  let r = named ask and privileges = privileges_named ask and roles = Users.roles_named ask in
  if r.role = "" then Refused.refuse 2 "Role name must be non-empty";
  if Built_in.is r then Refused.refuse 2 "Cannot create roles with the same name as a built-in role";
  Users.no_restrictions ask;
  stays_within r privileges roles;
  can_have ask r roles;
  let doc =
    Bson.doc [ ("_id", String (id r)); ("role", String r.role); ("db", String r.db); ("privileges", bson_of_privileges privileges); ("roles", bson_of_roles roles) ]
  in
  let e, c = Users.kept ask Accounts.roles in
  (try ignore (Engine.insert e c doc) with Refused.Refused (11000, _) -> Refused.refuse 51002 "Role \"%s\" already exists" (Role.shown r));
  []

(* what is there is changed, and has effect for all that have it *)
let change (ask : Ask.t) r f =
  if not (Users.change ask Accounts.roles (id r) f) then not_found r;
  Accounts.all_changed ask.server.accounts;
  []

let update (ask : Ask.t) =
  let r = named ask and there = Fields.there ask.cmd in
  if not (there "privileges" || there "roles" || there "authenticationRestrictions") then Refused.refuse 2 "Must specify at least one field to update in updateRole";
  Users.no_restrictions ask;
  if Built_in.is r then not_found r;
  if Accounts.role ask.server.accounts r = None then Refused.refuse 31 "Could not find role: %s" (Role.shown r);
  let privileges = privileges_named ask and roles = Users.roles_named ask in
  stays_within r privileges roles;
  can_have ask r roles;
  let set name v doc = if there name then Users.with_field doc name v else doc in
  change ask r (fun doc -> set "privileges" (bson_of_privileges privileges) (set "roles" (bson_of_roles roles) doc))

let change_roles f (ask : Ask.t) =
  let r = named ask and roles = Users.some_roles ask in
  not_built_in r;
  if Accounts.role ask.server.accounts r = None then not_found r;
  if ask.name = "grantRolesToRole" then begin stays_within r [] roles; can_have ask r roles end;
  change ask r (fun doc -> Users.with_roles doc (f roles))

let grant_roles = change_roles Users.added
let revoke_roles = change_roles Users.removed

let change_privileges f (ask : Ask.t) =
  let r = named ask and privileges = privileges_named ask in
  if privileges = [] then Refused.refuse 2 "%s command requires a non-empty \"privileges\" array" ask.name;
  not_built_in r;
  if ask.name = "grantPrivilegesToRole" then stays_within r privileges [];
  let changed doc = Users.with_field doc "privileges" (bson_of_privileges (f (List.map Privilege.of_bson (Fields.list doc "privileges")) privileges)) in
  change ask r changed

let grant_privileges = change_privileges ( @ )
let revoke_privileges = change_privileges Privilege.without

(* ---- away ---------------------------------------------------------------------------------------------------- *)

(* who had them has them no more *)
let remove (ask : Ask.t) which =
  let accounts = ask.server.accounts in
  let gone = List.filter which (Accounts.made_roles accounts) in
  let had doc = List.exists (fun r -> List.mem r gone) (Accounts.roles_of doc) in
  let take_from collection =
    let one doc = match Fields.text doc "_id" with Some id when had doc -> ignore (Users.change ask collection id (fun doc -> Users.with_roles doc (Users.removed gone))) | _ -> () in
    List.iter one (Accounts.all accounts collection)
  in
  let e, c = Users.kept ask Accounts.roles in
  List.iter (fun r -> ignore (Engine.remove e c (Users.by_id (id r)))) gone;
  if gone <> [] then begin take_from Accounts.users; take_from Accounts.roles end;
  Accounts.all_changed accounts;
  List.length gone

let drop (ask : Ask.t) =
  let r = named ask in
  not_built_in r;
  if remove ask (( = ) r) = 0 then Refused.refuse 31 "Could not find role: %s" (Role.shown r);
  []

let drop_all (ask : Ask.t) = let n = remove ask (fun r -> r.db = ask.db) in Answer.values [ ("n", Int n) ]

(* ---- which there are ------------------------------------------------------------------------------------------- *)

let info_fields = Fields.[ ("showBuiltinRoles", Flag); ("showPrivileges", Any); ("showAuthenticationRestrictions", Flag) ]

(* [None] for all of the database *)
let asked_for (ask : Ask.t) =
  match Bson.get ask.cmd ask.name with
  | Some (Array names) -> Some (List.map (Role.of_bson ~db:ask.db) names)
  | Some v when Fields.whole v <> None -> None
  | v -> Some [ Role.of_bson ~db:ask.db (Option.value ~default:Bson.Null v) ]

let described (ask : Ask.t) ~privileges (r : Role.t) =
  let accounts = ask.server.accounts and built_in = Built_in.is r in
  let doc = Accounts.role accounts r in
  let brings = match doc with Some doc -> Accounts.roles_of doc | None -> [] in
  let inherited = Accounts.inherited accounts brings in
  let shown privileges = Bson.Array (List.map Privilege.bson privileges) in
  Bson.Document
    ((if built_in then [] else [ ("_id", Bson.str (id r)) ])
    @ [ ("role", Bson.str r.role); ("db", String r.db) ]
    @ (if privileges then [ ("privileges", shown (Accounts.own_privileges accounts r)) ] else [])
    @ [ ("roles", bson_of_roles brings); ("inheritedRoles", bson_of_roles inherited) ]
    @ (if privileges then [ ("inheritedPrivileges", shown (Accounts.privileges accounts (r :: inherited))) ] else [])
    @ [ ("isBuiltin", Bson.Bool built_in) ])

let info (ask : Ask.t) =
  let accounts = ask.server.accounts in
  let made db = List.filter (fun (r : Role.t) -> r.db = db) (Accounts.made_roles accounts) in
  let wanted =
    match asked_for ask with
    | Some roles -> List.filter (Accounts.there_is accounts) roles
    | None -> made ask.db @ if Fields.flag ask.cmd "showBuiltinRoles" then Built_in.all ~db:ask.db else []
  in
  match Bson.get ask.cmd "showPrivileges" with
  | Some (String "asUserFragment") ->
    let inherited = Accounts.inherited accounts wanted in
    let privileges = Bson.Array (List.map Privilege.bson (Accounts.privileges accounts inherited)) in
    Answer.values [ ("userFragment", Bson.doc [ ("roles", bson_of_roles wanted); ("inheritedRoles", bson_of_roles inherited); ("inheritedPrivileges", privileges) ]) ]
  | _ -> Answer.values [ ("roles", Array (List.map (described ask ~privileges:(Fields.flag ask.cmd "showPrivileges")) wanted)) ]
