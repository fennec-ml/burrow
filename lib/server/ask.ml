open Burrow
open Query

type retry = { number : int64; perhaps : bool }

type t = {
  server : Server.t;
  peer : Peer.t;
  running : Running.t;
  db : string;
  name : string;
  cmd : Bson.t;
  size : int;
  session : string option;
  place : Transaction.place option;
  snapshot : Snapshots.state option;
  retry : retry option;
  seen : Seen.t;
}

let pace ask () = Running.step ask.running
let effort ask = Seen.effort ask.seen
let tx ask = match ask.place with Some p -> Some p.tx | None -> Option.bind ask.snapshot Snapshots.tx

let within ask snapshot f =
  match snapshot with Some state -> Snapshots.reading ask.server.snapshots state (fun () -> f { ask with snapshot }) | None -> f ask

let as_of ask = match ask.snapshot with Some state -> [ ("atClusterTime", Answer.time (Snapshots.time state)) ] | None -> []
let made ask f = match ask.place with Some p -> Made.value p.made f | None -> f ()

let done_before ask engine =
  match (ask.retry, ask.session) with
  | Some { number; perhaps = true }, Some session -> (
    match Retries.look engine ~session () with
    | Some (last, what) when last = number -> Some what
    | Some (last, _) when last > number -> Session.passed session ~last number
    | _ -> None)
  | _ -> None

(* ---- names ---------------------------------------------------------------------------------------- *)

let namespace ask name = ask.db ^ "." ^ name

(* One with a $ may be asked for, and is not there. *)
let collection_name ask (v : Bson.t option) =
  match v with
  | Some (String name | Symbol name) ->
    if name = "" || name.[0] = '.' then Refused.refuse 73 "Invalid namespace specified: %s" (if name = "" then ask.db else namespace ask name);
    if String.contains name '\000' then Refused.refuse 73 "namespaces cannot have embedded null characters";
    name
  | Some (Binary _) -> Refused.refuse 73 "Collection name must be provided. UUID is not valid in this context"
  | Some v -> Refused.refuse 73 "Collection name has invalid type %s" (Schema.type_name v)
  | None -> Fields.missing ask.name "collection"

(* The log of a replica set, which has begun: nobody writes it as he likes. *)
let is_log ask name =
  name = "oplog.rs" && ask.db = "local" && match ask.server.replica_set with Some { configuration = Some _; _ } -> true | _ -> false

(* with that of its database *)
let longest = 255

(* Some of the system's own collections can be written as any other, for whom has the right to: a dump of users is restored so. *)
let to_write ask name =
  let known = function
    | "system.js" | "system.users" -> true
    | "system.roles" | "system.version" | "system.backup_users" -> ask.db = "admin"
    | "system.sessions" -> ask.db = "config"
    | "system.replset" -> ask.db = "local"
    | _ -> false
  in
  if String.contains name '$' then Refused.refuse 73 "Invalid collection name: %s" name;
  if is_log ask name then Refused.refuse 73 "cannot write to %s" (namespace ask name);
  if String.starts_with ~prefix:"system." name && not (known name) then begin
    if name = "system.views" || name = "system.profile" then Refused.refuse 73 "cannot write to %s" (namespace ask name);
    Refused.refuse 73 "Invalid system namespace: %s" (namespace ask name)
  end;
  if String.length (namespace ask name) > longest then
    Refused.refuse 73 "Fully qualified namespace is too long. Namespace: %s Max: %d" (namespace ask name) longest;
  name

(* ---- where ------------------------------------------------------------------------------------------ *)

let engine ask = Server.get ask.server ask.db

(* what a transaction asks of has to be there, for it holds its state *)
let engine_opt ask =
  match (ask.place, ask.snapshot) with
  | Some _, _ -> Some (engine ask)
  | None, Some state -> Snapshots.engine state
  | None, None -> Server.find ask.server ask.db

let with_uuid ask uuid =
  let has e name = Engine.uuid (Engine.collection e name) = uuid in
  Option.bind (engine_opt ask) (fun e -> List.find_opt (has e) (Engine.collection_names e))

(* These, which only read, take the UUID instead of the name. *)
let by_uuid = [ "find"; "count"; "distinct"; "listIndexes" ]

let collection ask =
  match ask.cmd with
  | Document ((_, Binary { subtype; data }) :: _) when List.mem ask.name by_uuid -> (
    if subtype <> 4 || String.length data <> 16 then Refused.refuse 207 "uuid must be a 16-byte binary field with UUID (4) subtype";
    match with_uuid ask data with Some name -> name | None -> Refused.refuse 26 "Unable to resolve %s" (Shown.uuid data))
  | Document ((_, v) :: _) -> collection_name ask (Some v)
  | _ -> collection_name ask None

let existing ask name = Option.bind (engine_opt ask) (fun e -> Option.map (fun c -> (e, c)) (Engine.collection_opt e ?tx:(tx ask) name))

let there ask name =
  match existing ask name with Some found -> found | None -> Refused.refuse 26 "ns does not exist: %s" (namespace ask name)

let no_view ask c =
  if Engine.is_view c then Refused.refuse 166 "Namespace %s is a view, not a collection" (namespace ask (Engine.name c))

(* ---- options that several commands have ---------------------------------------------------------------- *)

let refuse_option name = Refused.refuse 72 "Burrow does not have the option '%s'" name

let collation_fields =
  Fields.(make ~needed:[ "locale" ]
    [ ("locale", Text); ("caseLevel", Flag); ("caseFirst", Text); ("strength", Number); ("numericOrdering", Flag); ("alternate", Text); ("maxVariable", Text);
      ("normalization", Flag); ("backwards", Flag); ("version", Text) ])

let collation t =
  match Fields.object_opt t "collation" with
  | None | Some (Document []) -> ()
  | Some c -> (
    Fields.check_all collation_fields "collation" c;
    match Fields.text c "locale" with
    | Some "simple" -> ()
    | Some "" -> Refused.refuse 2 "Field 'locale' cannot be the empty string in: %s" (Shown.value c)
    | locale -> Refused.refuse 72 "Burrow compares text byte for byte, and has no collation '%s'" (Option.value ~default:"" locale))

let vars ask t =
  match (Variables.of_let (Fields.object_ t "let"), ask.place) with
  | [], None -> None
  | vars, None -> Some vars
  | vars, Some p -> Some (("NOW", ref p.now) :: vars)
