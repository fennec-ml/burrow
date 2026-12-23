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
  retry : retry option;
}

let pace ask () = Running.step ask.running
let tx ask = Option.map (fun (p : Transaction.place) -> p.tx) ask.place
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

let collection_name ask (v : Bson.t option) =
  match v with
  | Some (String name) when name = "" || name.[0] = '.' || String.contains name '$' || String.contains name '\000' ->
    Refused.refuse 73 "Invalid namespace specified: %s" (namespace ask name)
  | Some (String name) -> name
  | Some v -> Refused.refuse 73 "Collection name has invalid type %s" (Schema.type_name v)
  | None -> Fields.missing ask.name "collection"

let collection ask = match ask.cmd with Document ((_, v) :: _) -> collection_name ask (Some v) | _ -> collection_name ask None

(* Some of the system's own collections can be written as any other, for whom has the right to: a dump of users is restored so. *)
let not_system ask name =
  let known = function
    | "system.js" | "system.users" -> true
    | "system.roles" | "system.version" | "system.backup_users" -> ask.db = "admin"
    | "system.sessions" -> ask.db = "config"
    | "system.replset" -> ask.db = "local"
    | _ -> false
  in
  if String.starts_with ~prefix:"system." name && not (known name) then begin
    if name = "system.views" || name = "system.profile" then Refused.refuse 73 "cannot write to %s" (namespace ask name);
    Refused.refuse 73 "Invalid system namespace: %s" (namespace ask name)
  end;
  name

(* ---- where ------------------------------------------------------------------------------------------ *)

let engine ask = Server.get ask.server ask.db

(* what a transaction asks of has to be there, for it holds its state *)
let engine_opt ask = if ask.place <> None then Some (engine ask) else Server.find ask.server ask.db

let existing ask name = Option.bind (engine_opt ask) (fun e -> Option.map (fun c -> (e, c)) (Engine.collection_opt e ?tx:(tx ask) name))

let there ask name =
  match existing ask name with Some found -> found | None -> Refused.refuse 26 "ns does not exist: %s" (namespace ask name)

let no_view ask c =
  if Engine.is_view c then Refused.refuse 166 "Namespace %s is a view, not a collection" (namespace ask (Engine.name c))

(* ---- options that several commands have ---------------------------------------------------------------- *)

let refuse_option name = Refused.refuse 72 "Burrow does not have the option '%s'" name

let collation t =
  match Fields.object_opt t "collation" with
  | None | Some (Document []) -> ()
  | Some c -> (
    match Bson.get c "locale" with
    | Some (String "simple") -> ()
    | Some (String locale) -> Refused.refuse 72 "Burrow compares text byte for byte, and has no collation '%s'" locale
    | Some v -> Fields.wrong "collation.locale" v " 'string'"
    | None -> Fields.missing "collation" "locale")

let vars ask t =
  match (Variables.of_let (Fields.object_ t "let"), ask.place) with
  | [], None -> None
  | vars, None -> Some vars
  | vars, Some p -> Some (("NOW", ref p.now) :: vars)
