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
  | Some (Binary _) -> Refused.refuse 207 "uuid must be a 16-byte binary field with UUID (4) subtype"
  | Some v -> Refused.refuse 73 "Collection name has invalid type %s" (Schema.type_name v)
  | None -> Fields.missing ask.name "collection"

let collection ask = match ask.cmd with Document ((_, v) :: _) -> collection_name ask (Some v) | _ -> collection_name ask None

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
  if String.starts_with ~prefix:"system." name && not (known name) then begin
    if name = "system.views" || name = "system.profile" then Refused.refuse 73 "cannot write to %s" (namespace ask name);
    Refused.refuse 73 "Invalid system namespace: %s" (namespace ask name)
  end;
  name

(* ---- where ------------------------------------------------------------------------------------------ *)

let engine ask = Server.get ask.server ask.db

(* what a transaction asks of has to be there, for it holds its state *)
let engine_opt ask =
  match (ask.place, ask.snapshot) with
  | Some _, _ -> Some (engine ask)
  | None, Some state -> Snapshots.engine state
  | None, None -> Server.find ask.server ask.db

let existing ask name = Option.bind (engine_opt ask) (fun e -> Option.map (fun c -> (e, c)) (Engine.collection_opt e ?tx:(tx ask) name))

let there ask name =
  match existing ask name with Some found -> found | None -> Refused.refuse 26 "ns does not exist: %s" (namespace ask name)

let no_view ask c =
  if Engine.is_view c then Refused.refuse 166 "Namespace %s is a view, not a collection" (namespace ask (Engine.name c))

(* ---- options that several commands have ---------------------------------------------------------------- *)

let refuse_option name = Refused.refuse 72 "Burrow does not have the option '%s'" name

let vars ask ?tx:within ?of_ t =
  let now = match ask.place with Some p -> [ ("NOW", ref p.now) ] | None -> [] in
  let said = Vars.make ?collation:(Fields.object_opt t "collation") now and tx = match within with None -> tx ask | tx -> tx in
  Variables.of_let (match of_ with Some (e, c) -> Engine.vars e ?tx c said | None -> said) (Fields.object_ ask.cmd "let")
