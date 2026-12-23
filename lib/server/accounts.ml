open Burrow

type t = {
  databases : Databases.t;
  given : Account.t list;
  required : bool;
  known : (string, Account.t) Hashtbl.t; (* those that were asked for, by their ids *)
  mutable some : bool; (* there is or was one *)
}

let home = "admin"
let users = "system.users"
let roles = "system.roles"
let version = (home, "system.version")
let id ~db name = db ^ "." ^ name

(* ---- what is written down --------------------------------------------------------------------------------- *)

let all t collection =
  match Databases.find t.databases home with
  | None -> []
  | Some e -> ( match Engine.collection_opt e collection with None -> [] | Some c -> Engine.find e c (Document []))

let one t collection id =
  Option.bind (Databases.find t.databases home) (fun e ->
      Option.bind (Engine.collection_opt e collection) (fun c -> Engine.find_one e c (Bson.doc [ ("_id", String id) ])))

let user t ~db name = one t users (id ~db name)
let role t (r : Role.t) = one t roles (id ~db:r.db r.role)

let roles_of doc = List.map (Role.of_bson ~db:"") (Fields.list doc "roles")

let made_roles t =
  let one doc = match (Fields.text doc "role", Fields.text doc "db") with Some role, Some db -> Some (Role.make role ~db) | _ -> None in
  List.filter_map one (all t roles)

(* ---- roles ---------------------------------------------------------------------------------------------------- *)

let own_privileges t r =
  match Built_in.privileges r with
  | Some privileges -> privileges
  | None -> Option.fold ~none:[] ~some:(fun doc -> List.filter_map Privilege.kept (Fields.list doc "privileges")) (role t r)

let given_by t r = if Built_in.is r then [] else Option.fold ~none:[] ~some:roles_of (role t r)

(* they can go in a circle *)
let inherited t roles =
  let rec go seen r = if List.mem r seen then seen else List.fold_left go (seen @ [ r ]) (given_by t r) in
  List.fold_left go [] roles

let privileges t roles = Privilege.merge (List.concat_map (own_privileges t) roles)
let there_is t r = Built_in.is r || role t r <> None
let may t account roles = let inherited = inherited t roles in Account.may account roles ~inherited (privileges t inherited)

(* ---- accounts ---------------------------------------------------------------------------------------------------- *)

let make databases ~given ~required =
  let t = { databases; given = List.map fst given; required = required || given <> []; known = Hashtbl.create 16; some = false } in
  List.iter (fun (account, roles) -> may t account roles) given;
  t

let required t = t.required

(* Whoever may come from some places only, as a restored dump can say, may not come at all: Burrow does not look at places. *)
let refresh t account =
  match user t ~db:account.Account.db account.name with
  | Some doc ->
    let is_restricted = Fields.list doc "authenticationRestrictions" <> [] in
    Account.can_log_in account (if is_restricted then [] else Account.credentials_of_bson (Fields.object_ doc "credentials"));
    may t account (roles_of doc)
  | None -> Account.is_gone account; Hashtbl.remove t.known (id ~db:account.db account.name)

let made t ~db name =
  let id = id ~db name in
  match Hashtbl.find_opt t.known id with
  | Some a -> Some a
  | None when user t ~db name = None -> None
  | None ->
    let account = Account.make name ~db in
    Hashtbl.replace t.known id account;
    refresh t account;
    Some account

(* The program's own can name any database, as the last part of an address is often the one that they work in. *)
let find t ~db name =
  match List.find_opt (fun (a : Account.t) -> a.name = name) t.given with
  | Some given when given.db = db -> Some given
  | given -> ( match made t ~db name with None -> given | made -> made)

let changed t ~db name =
  t.some <- true;
  Option.iter (refresh t) (Hashtbl.find_opt t.known (id ~db name))

let all_changed t =
  List.iter (fun (a : Account.t) -> may t a a.roles) t.given;
  List.iter (refresh t) (List.of_seq (Hashtbl.to_seq_values t.known))

let exist t =
  if not t.some then t.some <- t.given <> [] || all t users <> [];
  t.some

(* whoever is at this machine can make the first one *)
let for_the_first = Privilege.(rights [ on home "" [ "createUser"; "grantRole" ]; on_cluster [ "replSetConfigure"; "replSetGetStatus" ] ])

(* ---- the program's own ----------------------------------------------------------------------------------------------- *)

let is_given t ~db name = List.exists (fun (a : Account.t) -> a.name = name && a.db = db) t.given

let given_documents t =
  let one (a : Account.t) =
    Bson.doc
      [ ("_id", String (id ~db:a.db a.name)); ("user", String a.name); ("db", String a.db); ("credentials", Account.credentials_bson a.credentials);
        ("roles", Array (List.map Role.bson a.roles)) ]
  in
  List.map one t.given
