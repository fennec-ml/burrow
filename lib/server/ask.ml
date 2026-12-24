open Burrow
open Query

type retry = { number : int64; perhaps : bool }

type functions = { mutable shared : (Engine.t option * Script.shared) list }

type t = {
  server : Server.t;
  peer : Peer.t;
  running : Running.t;
  db : string;
  name : string;
  cmd : Bson.t;
  documents : string list;
  size : int;
  session : string option;
  transaction : Transaction.t option;
  snapshot : Snapshots.state option;
  retry : retry option;
  seen : Seen.t;
  functions : functions;
}

let pace ask () = Running.step ask.running
let host ask = { Query.Aggregate.nobody with pace = Some (pace ask) }
let effort ask = Seen.effort ask.seen
let tx ask = Option.bind ask.snapshot Snapshots.tx

let within ask snapshot f =
  match snapshot with Some state -> Snapshots.reading state (fun () -> f { ask with snapshot }) | None -> f ask

let as_of ask = match ask.snapshot with Some state -> [ ("atClusterTime", Answer.time (Snapshots.time state)) ] | None -> []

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

let engine ask =
  let get () = Server.get ask.server ask.db in
  match ask.transaction with Some t -> Transaction.engine t ask.db get | None -> get ()

let engine_opt ask =
  let find () = Server.find ask.server ask.db in
  match (ask.transaction, ask.snapshot) with
  | Some t, _ -> Transaction.engine_opt t ask.db find
  | None, Some state -> Snapshots.engine state
  | None, None -> find ()

let with_uuid ask uuid =
  let tx = tx ask in
  let has e name = Option.fold ~none:false ~some:(fun c -> Engine.uuid c = uuid) (Engine.collection_opt e ?tx name) in
  Option.bind (engine_opt ask) (fun e -> List.find_opt (has e) (Engine.collection_names ?tx e))

(* These, which only read, take the UUID instead of the name. *)
let by_uuid = [ "find"; "count"; "distinct"; "listIndexes" ]

let collection ask =
  match ask.cmd with
  | Document ((_, Binary { subtype; data }) :: _) when List.mem ask.name by_uuid -> (
    if subtype <> 4 || String.length data <> 16 then Refused.refuse 207 "uuid must be a 16-byte binary field with UUID (4) subtype";
    match with_uuid ask data with Some name -> name | None -> Refused.refuse 26 "Unable to resolve %s" (Message.uuid data))
  | Document ((_, v) :: _) -> collection_name ask (Some v)
  | _ -> collection_name ask None

let existing ask name = Option.bind (engine_opt ask) (fun e -> Option.map (fun c -> (e, c)) (Engine.collection_opt e ?tx:(tx ask) name))

let there ask name =
  match existing ask name with Some found -> found | None -> Refused.refuse 26 "ns does not exist: %s" (namespace ask name)

let no_view ask c =
  if Engine.is_view c then Refused.refuse 166 "Namespace %s is a view, not a collection" (namespace ask (Engine.name c))

(* ---- options that several commands have ---------------------------------------------------------------- *)

let is_raw ask c = Fields.flag ask.cmd "rawData" && match Engine.kind c with Series _ -> true | _ -> false
let refuse_option name = Refused.refuse 72 "Burrow does not have the option '%s'" name

(* the functions that somebody has put into the database for others *)
let stored ask ?tx engine () =
  let found () = match engine with Some e -> Option.map (fun c -> (e, c)) (Engine.collection_opt e ?tx "system.js") | None -> existing ask "system.js" in
  let read () = match found () with Some (e, c) -> Engine.find e ?tx c (Document []) | None -> [] in
  match tx with Some tx -> Engine.aside tx read | None -> read ()

let shared_in ask engine =
  match List.find_opt (fun (of_, _) -> Option.equal ( == ) of_ engine) ask.functions.shared with
  | Some (_, shared) -> shared
  | None ->
    let beside = match ask.functions.shared with (_, beside) :: _ -> Some beside | [] -> None in
    let shared = Script.share ?beside () in
    ask.functions.shared <- (engine, shared) :: ask.functions.shared;
    shared

let end_functions { shared } = List.iter (fun (_, shared) -> Script.rest shared) shared

(* no field of a client has this name *)
let scope = "$scope"

let vars ask ?tx:within ?of_ t =
  let scope () = Option.map Bson.fields (Fields.object_opt t scope) in
  let tx = match within with None -> tx ask | tx -> tx in
  let engine = Option.map fst of_ in
  let scripts = Script.make ~shared:(shared_in ask engine) ~stored:(stored ask ?tx engine) ~scope () in
  let said = Vars.(scripted ~scripts (make ?collation:(Fields.object_opt t "collation") [])) in
  Variables.of_let (match of_ with Some (e, c) -> Engine.vars e ?tx c said | None -> { said with meta = Scored.of_records }) (Fields.object_ ask.cmd "let")
