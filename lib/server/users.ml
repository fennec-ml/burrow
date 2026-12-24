open Burrow
open Query

(* ---- where they are written down -------------------------------------------------------------------------- *)

let unique name = Bson.doc [ (name, Int 1); ("db", Int 1) ]

let by_id id = Bson.doc [ ("_id", String id) ]

let kept (ask : Ask.t) collection =
  let e = Server.get ask.server Accounts.home in
  let c = Engine.collection e collection in
  let name = if collection = Accounts.users then "user" else "role" in
  Engine.ensure_index e c ~name:(name ^ "_1_db_1") ~keys:(unique name) ~unique:true ~sparse:false;
  (* mongodump and mongorestore take only those along that have this *)
  let version = by_id "authSchema" in
  if Kept.find ask.server Accounts.version version = None then
    Kept.write ask.server Accounts.version ~instead_of:version (Bson.doc [ ("_id", String "authSchema"); ("currentVersion", Int 5) ]);
  (e, c)

(* reads the document, and writes what has become of it, with nothing between *)
let change (ask : Ask.t) collection id f =
  let e, c = kept ask collection in
  Engine.together e (fun tx ->
      match Engine.find_one e ~tx c (by_id id) with
      | None -> false
      | Some doc -> ignore (Engine.update e ~tx c ~multi:false ~upsert:false (by_id id) (f doc)); true)

let with_field doc name v =
  let changed = List.map (fun (n, old) -> (n, if n = name then v else old)) (Bson.fields doc) in
  Bson.Document (if Bson.get doc name = None then changed @ [ (name, v) ] else changed)

(* ---- what a command says ------------------------------------------------------------------------------------ *)

let name_asked (ask : Ask.t) = Option.value ~default:"" (Fields.text ask.cmd ask.name)
let roles_named (ask : Ask.t) =
  let all = match Bson.get ask.cmd "roles" with Some (Array all) -> all | _ -> [] in
  List.map (Role.of_bson ~db:ask.db) all


let check_roles (ask : Ask.t) roles =
  List.iter (fun r -> if not (Accounts.there_is ask.server.accounts r) then Refused.refuse 31 "Could not find role: %s" (Role.shown r)) roles

let some_roles (ask : Ask.t) =
  match roles_named ask with [] -> Refused.refuse 2 "%s command requires a non-empty \"roles\" array" ask.name | roles -> roles

let unless_given (ask : Ask.t) name =
  if Accounts.is_given ask.server.accounts ~db:ask.db name then
    Refused.refuse 20 "User %s was named when this server was started, and is not changed by a client" name

let no_restrictions (ask : Ask.t) = if Fields.list ask.cmd "authenticationRestrictions" <> [] then Ask.refuse_option "authenticationRestrictions"

let mechanisms (ask : Ask.t) =
  let one (v : Bson.t) =
    match List.find_opt (fun m -> v = String (Scram.name m)) Scram.mechanisms with
    | Some mechanism -> mechanism
    | None -> Refused.refuse 2 "Unknown auth mechanism '%s'" (match v with String s -> s | v -> Message.value v)
  in
  match Bson.get ask.cmd "mechanisms" with
  | None | Some Null -> None
  | Some (Array []) -> Refused.refuse 2 "mechanisms field must not be empty"
  | Some v -> Some (List.map one (match v with Array l -> l | _ -> []))

(* This takes some ten milliseconds of computing on purpose. *)
let credentials (ask : Ask.t) ~user ~mechanisms password =
  let digested = not (Fields.flag ~default:true ask.cmd "digestPassword") in
  if List.mem Scram.Sha256 mechanisms then
    if digested then Refused.refuse 2 "Use of SCRAM-SHA-256 requires undigested passwords" else Password.check password;
  let rounds : Scram.mechanism -> int = function Sha1 -> ask.server.tuning.sha1_rounds | Sha256 -> ask.server.tuning.sha256_rounds in
  Account.with_password ~mechanisms ~digested ~pace:(fun () -> Running.step ask.running) ~rounds ~user password

(* ---- making and changing ---------------------------------------------------------------------------------------- *)

let shared = Fields.[ ("digestPassword", Flag); ("mechanisms", List); ("authenticationRestrictions", List); ("customData", Object); ("roles", List); ("pwd", Text) ]
let create_fields = ("createUser", Fields.Text) :: shared

let create (ask : Ask.t) =
  let user = name_asked ask and db = ask.db in
  if db = "local" then Refused.refuse 2 "Cannot create users in the local database";
  if db = "$external" then Refused.refuse 72 "Burrow knows users by their passwords alone, and has none in $external";
  if user = "" then Refused.refuse 2 "User document needs 'user' field to be non-empty";
  no_restrictions ask;
  let mechanisms = Option.value ~default:Scram.mechanisms (mechanisms ask) and roles = roles_named ask in
  let password =
    match Fields.text ask.cmd "pwd" with
    | Some password -> password
    | None -> Refused.refuse 2 "Must provide a 'pwd' field for all user documents, except those with '$external' as the user's source db"
  in
  let credentials = credentials ask ~user ~mechanisms password in
  check_roles ask roles;
  let exists () = Refused.refuse 51003 "User \"%s\" already exists" (Account.shown ~db user) in
  if Accounts.is_given ask.server.accounts ~db user then exists ();
  let doc =
    Bson.Document
      ([ ("_id", Bson.str (Accounts.id ~db user)); ("userId", Binary { subtype = 4; data = Sessions.uuid () }); ("user", String user); ("db", String db);
         ("credentials", Account.credentials_bson credentials) ]
      @ (match Fields.object_opt ask.cmd "customData" with Some data -> [ ("customData", data) ] | None -> [])
      @ [ ("roles", Array (List.map Role.bson roles)) ])
  in
  let e, c = kept ask Accounts.users in
  (try ignore (Engine.insert e c doc) with Refused.Refused (11000, _) -> exists ());
  Accounts.changed ask.server.accounts ~db user;
  []

let update_fields = ("updateUser", Fields.Text) :: shared

let update (ask : Ask.t) =
  let user = name_asked ask and db = ask.db and there = Fields.there ask.cmd in
  if not (List.exists (fun (name, _) -> name <> "digestPassword" && there name) shared) then
    Refused.refuse 2 "Must specify at least one field to update in updateUser";
  unless_given ask user;
  no_restrictions ask;
  let not_found () = Refused.refuse 11 "User %s not found" (Account.shown ~db user) in
  let old = match Accounts.user ask.server.accounts ~db user with Some doc -> Account.credentials_of_bson (Fields.object_ doc "credentials") | None -> not_found () in
  let had = List.map (fun (c : Scram.credential) -> c.mechanism) old in
  let kept = Option.value ~default:had (mechanisms ask) in
  let credentials =
    match Fields.text ask.cmd "pwd" with
    | Some password -> Some (credentials ask ~user ~mechanisms:(if there "mechanisms" then kept else Scram.mechanisms) password)
    | None when not (there "mechanisms") -> None
    | None when List.for_all (fun m -> List.mem m had) kept -> Some (List.filter (fun (c : Scram.credential) -> List.mem c.mechanism kept) old)
    | None -> Refused.refuse 2 "mechanisms field must be a subset of previously set mechanisms"
  in
  let roles = if there "roles" then Some (roles_named ask) else None in
  Option.iter (check_roles ask) roles;
  let set name v doc = match v with Some v -> with_field doc name v | None -> doc in
  let changed doc =
    set "credentials" (Option.map Account.credentials_bson credentials) doc
    |> set "customData" (Fields.object_opt ask.cmd "customData")
    |> set "roles" (Option.map (fun roles -> Bson.Array (List.map Role.bson roles)) roles)
  in
  if not (change ask Accounts.users (Accounts.id ~db user) changed) then not_found ();
  Accounts.changed ask.server.accounts ~db user;
  []

(* ---- away ---------------------------------------------------------------------------------------------------------- *)

let drop (ask : Ask.t) =
  let user = name_asked ask and db = ask.db in
  unless_given ask user;
  let e, c = kept ask Accounts.users in
  if Engine.remove e c (by_id (Accounts.id ~db user)) = 0 then Refused.refuse 11 "User '%s' not found" (Account.shown ~db user);
  Accounts.changed ask.server.accounts ~db user;
  []

let drop_all (ask : Ask.t) =
  let e, c = kept ask Accounts.users in
  let n = Engine.remove e ~multi:true c (Bson.doc [ ("db", String ask.db) ]) in
  Accounts.all_changed ask.server.accounts;
  Answer.values [ ("n", Int n) ]

(* ---- their roles ------------------------------------------------------------------------------------------------------ *)

let with_roles doc f = with_field doc "roles" (Array (List.map Role.bson (f (Accounts.roles_of doc))))
let added roles had = had @ List.filter (fun r -> not (List.mem r had)) (List.sort_uniq compare roles)
let removed roles had = List.filter (fun r -> not (List.mem r roles)) had

let change_roles f (ask : Ask.t) =
  let user = name_asked ask and db = ask.db in
  unless_given ask user;
  let roles = some_roles ask in
  check_roles ask roles;
  if not (change ask Accounts.users (Accounts.id ~db user) (fun doc -> with_roles doc (f roles))) then
    Refused.refuse 11 "Could not find user \"%s\" for db \"%s\"" user db;
  Accounts.changed ask.server.accounts ~db user;
  []

let grant = change_roles added
let revoke = change_roles removed

(* ---- who there is ------------------------------------------------------------------------------------------------------- *)

let info_fields =
  Fields.[ ("showCredentials", Flag); ("showCustomData", Flag); ("showPrivileges", Truth); ("showAuthenticationRestrictions", Flag); ("filter", Object) ]

type asked = Everybody | All_here | These of (string * string) list

let asked_for (ask : Ask.t) =
  let name (v : Bson.t) =
    match v with
    | String user -> (user, ask.db)
    | Document _ -> (
      match Fields.text v "user" with
      | Some user -> (
        match Bson.get v "db" with
        | None -> (user, ask.db)
        | Some (String db) -> (user, db)
        | Some v -> Refused.refuse 2 "UserName must contain a string field named: db. But, has type %s" (Schema.type_name v))
      | None -> Refused.refuse 2 "UserName must contain a field named: user")
    | _ -> Refused.refuse 2 "UserName must be either a string or an object"
  in
  match Bson.get ask.cmd ask.name with
  | Some (Array names) -> These (List.map name names)
  | Some (Document [ ("forAllDBs", _) ]) -> Everybody
  | Some v when Bson.as_float v = Some 1. -> All_here
  | v -> These [ name (Option.value ~default:Bson.Null v) ]

let described (ask : Ask.t) doc =
  let accounts = ask.server.accounts and credentials = Fields.object_ doc "credentials" in
  let roles = Accounts.roles_of doc in
  let shown (name, _) =
    match name with "credentials" -> Fields.flag ask.cmd "showCredentials" | "customData" -> Fields.flag ~default:true ask.cmd "showCustomData" | _ -> true
  in
  let inherited =
    if not (Fields.flag ask.cmd "showPrivileges") then []
    else
      let inherited = Accounts.inherited accounts roles in
      [ ("inheritedRoles", Bson.Array (List.map Role.bson inherited));
        ("inheritedPrivileges", Array (List.map Privilege.bson (Accounts.privileges accounts inherited))); ("inheritedAuthenticationRestrictions", Array []) ]
  in
  let mechanisms = List.map (fun (name, _) -> Bson.String name) (Bson.fields credentials) in
  Bson.Document (List.filter shown (Bson.fields doc) @ [ ("mechanisms", Bson.Array mechanisms) ] @ inherited)

let info (ask : Ask.t) =
  let accounts = ask.server.accounts and asked = asked_for ask in
  let all = Accounts.given_documents accounts @ Accounts.all accounts Accounts.users in
  let is_of name db doc = Fields.text doc name = Some db in
  let which =
    match asked with
    | Everybody -> fun _ -> true
    | All_here -> is_of "db" ask.db
    | These names -> fun doc -> List.exists (fun (user, db) -> is_of "user" user doc && is_of "db" db doc) names
  in
  (match asked with
   | (Everybody | All_here) when Fields.flag ask.cmd "showPrivileges" ->
     Refused.refuse 20 "Privilege or restriction details require exact-match usersInfo queries"
   | _ -> ());
  Answer.values [ ("users", Array (Collections.selected ask (List.map (described ask) (List.filter which all)))) ]
