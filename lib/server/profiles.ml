open Burrow
open Query

type filter = { shown : Bson.t; matches : Bson.t -> bool }
type settings = { level : int; filter : filter option }

type batch = { documents : (string * Bson.t) Queue.t; written : unit Eio.Promise.t; tell : unit Eio.Promise.u }

type t = {
  sw : Eio.Switch.t;
  databases : Databases.t;
  usual : settings;
  settings : (string, settings) Hashtbl.t;  (* only what is not as usual *)
  mutable coming : batch option;  (* is written after the other one *)
  mutable writing : batch option;
}

(* shown as the conditions were given, and not in the order that they have in a plan *)
let filter selector =
  let matcher = Matcher.compile selector and one field = Parsed.conditions (Bson.Document [ field ]) in
  { shown = Parsed.together (List.concat_map one (Bson.fields selector)); matches = Matcher.matches matcher }

let nothing = { level = 0; filter = None }
let is_nothing settings = settings.level = 0 && settings.filter = None
let make ~sw ~usual databases = { sw; databases; usual; settings = Hashtbl.create 4; coming = None; writing = None }
let any t = Hashtbl.length t.settings > 0 || not (is_nothing t.usual)
let of_ t db = Option.value ~default:t.usual (Hashtbl.find_opt t.settings db)
let over t db = Hashtbl.remove t.settings db
let set t db settings = if is_nothing settings && is_nothing t.usual then over t db else Hashtbl.replace t.settings db settings

(* ---- where they go --------------------------------------------------------------------------------------- *)

(* as large as that of MongoDB *)
let size = 1024 * 1024

let prepared t db =
  let e = Databases.get t.databases db in
  let c = Engine.collection e Kind.profile in
  (match Engine.collection_opt e Kind.profile with
   | None -> Engine.create_collection e c ~kind:(Kind.capped size) ()
   | Some c -> ( match Engine.kind c with Capped _ -> () | _ -> Refused.refuse 48 "%s.%s exists but isn't capped" db Kind.profile));
  (e, c)

let prepare t db = ignore (prepared t db)

(* ---- writing them ------------------------------------------------------------------------------------------ *)

let most = 1000

(* Who profiles does not hear of a full disk here, for whoever writes next does. *)
let write t (db, documents) =
  match prepared t db with
  | e, c -> ignore (Engine.insert_many e ~ordered:false c documents)
  | exception (Refused.Refused _ | Engine.Closed | Store.(Full_disk | Disk_failed _)) -> ()

let write_batch t batch =
  let all = List.of_seq (Queue.to_seq batch.documents) in
  let of_ db = (db, List.filter_map (fun (of_, document) -> if of_ = db then Some document else None) all) in
  List.iter (fun db -> write t (of_ db)) (List.sort_uniq String.compare (List.map fst all))

let rec go_on t =
  t.writing <- t.coming;
  t.coming <- None;
  match t.writing with
  | None -> `Stop_daemon
  | Some batch -> Fun.protect (fun () -> write_batch t batch) ~finally:(Eio.Promise.resolve batch.tell); go_on t

let begin_ t document =
  let written, tell = Eio.Promise.create () in
  t.coming <- Some { documents = Queue.of_seq (Seq.return document); written; tell };
  if t.writing = None then Turns.alone (fun () -> Eio.Fiber.fork_daemon ~sw:t.sw (fun () -> go_on t))

let record t ~db document =
  match t.coming with
  | None -> begin_ t (db, document)
  | Some { documents; _ } ->
    if Queue.length documents >= most then ignore (Queue.pop documents);
    Queue.push (db, document) documents

let settle t = match (t.coming, t.writing) with Some batch, _ | None, Some batch -> Eio.Promise.await batch.written | None, None -> ()
