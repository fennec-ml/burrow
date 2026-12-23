module Driver = Driver
module Engine = Burrow.Engine
module Validation = Burrow.Validation

exception Unreachable = Driver.Unreachable

type tier =
  | Memory of (string, Minimongo.t) Hashtbl.t * Mutex.t
  | Embedded of Engine.t
  | Remote of Driver.database

type t = tier

type collection =
  | Mem of { it : Minimongo.t; others : string -> Minimongo.t }
  | Emb of Engine.t * Engine.collection
  | Rem of Driver.database * Driver.collection * string

let () = Burrow_system.install ()
let in_memory () = Memory (Hashtbl.create 16, Mutex.create ())
let embedded engine = Embedded engine

let connect_to ~sw ?net (url : Url.t) =
  match url with
  | Burrow { endpoint = Some _; _ } when Option.is_none net -> invalid_arg "Burrow_db.connect: this address opens a port, which takes ~net"
  | Memory -> in_memory ()
  | Mongo { uri; db } -> Remote (Driver.connect ~sw ~uri ~db)
  | Burrow { dir; db; endpoint; durability } ->
    let databases = Burrow.Databases.at ~sw ~durability dir in
    let engine = Burrow.Databases.get databases db in
    (match (endpoint, net) with
     | Some e, Some net -> Burrow_server.serve_endpoint ~sw ~net e databases
     | _ -> ());
    Embedded engine

let connect ~sw ?net address =
  match Url.parse address with Ok url -> connect_to ~sw ?net url | Error why -> invalid_arg ("Burrow_db.connect: " ^ why)

let from_env ~sw ?net () =
  match Option.map String.trim (Sys.getenv_opt "MONGO_URL") with
  | None | Some "" ->
    failwith
      "MONGO_URL is not set. It says where the database is: burrow:///var/lib/app/main on this disk, mongodb://… a server, \
       :memory: for a test"
  | Some address -> connect ~sw ?net address

let in_memory_collection (all, lock) name =
  Mutex.protect lock (fun () ->
      match Hashtbl.find_opt all name with
      | Some c -> c
      | None ->
        let c = Minimongo.create () in
        Hashtbl.replace all name c;
        c)

let collection t name =
  match t with
  | Memory (all, lock) -> Mem { it = in_memory_collection (all, lock) name; others = in_memory_collection (all, lock) }
  | Remote db -> Rem (db, db.collection name, name)
  | Embedded e -> Emb (e, Engine.collection e name)

let transaction = Tx.run
let on_commit = Tx.on_commit
let in_transaction () = Option.is_some (Tx.current ())

(* What a call works on is what the transaction, if there is one, sees of it. *)
let within f = match Tx.current () with None -> f None | Some tx -> Tx.step tx (fun () -> f (Some tx))
let mem tx m = match tx with Some tx -> Tx.in_memory tx m | None -> m
let session tx e = Option.map (fun tx -> Tx.in_engine tx e) tx
let rem tx db (c : Driver.collection) = match tx with Some tx -> c.within (Tx.in_remote tx db) | None -> c.direct

(* ---- writing ------------------------------------------------------------------------------------------ *)

let written t ~ordered (writes : Backend.write list) =
  within @@ fun tx ->
  (* in a transaction nothing is left of the others *)
  Writes.settle ~ordered:(ordered || Option.is_some tx)
    (match t with
     | Mem m -> Memory.write ~ordered (mem tx m.it) writes
     | Rem (db, c, _) -> (rem tx db c).write ~ordered (List.map Ids.for_server writes)
     | Emb (e, c) -> On_disk.write (e, c) ?tx:(session tx e) ~ordered writes)

let insert t d =
  let id, d = Ids.given d in
  (match t with
   | Mem m -> within (fun tx -> ignore (Minimongo.insert (mem tx m.it) d))
   | Rem _ -> ignore (written t ~ordered:true [ Insert d ])
   | Emb (e, c) -> within (fun tx -> ignore (Engine.insert e ?tx:(session tx e) c d)));
  id

let insert_many t docs =
  let ids, docs = List.split (List.map Ids.given docs) in
  if docs <> [] then ignore (written t ~ordered:true (List.map (fun d -> Backend.Insert d) docs));
  ids

let write ?(ordered = true) t writes =
  let with_id : Backend.write -> Backend.write = function Insert d -> Insert (snd (Ids.given d)) | w -> Writes.check w; w in
  match List.map with_id writes with [] -> Writes.nothing | writes -> written t ~ordered writes

let update t ~multi ~upsert ?filters selector change =
  match t with
  | Mem m -> within (fun tx -> Minimongo.update (mem tx m.it) ~multi ~upsert ?filters selector change)
  | Emb (e, c) ->
    let r =
      within (fun tx ->
          let tx = session tx e in
          Engine.update e ?tx ?pace:(On_disk.pace tx) c ~multi ~upsert ?filters ~make_id:Ids.make selector change)
    in
    if r.upserted = None then r.matched else 1
  | Rem _ ->
    let r = written t ~ordered:true [ Update { selector; change; multi; upsert; filters = Option.value ~default:[] filters } ] in
    if r.upserted = [] then r.matched else 1

let remove t selector =
  match t with
  | Mem m -> within (fun tx -> Minimongo.remove (mem tx m.it) selector)
  | Emb (e, c) -> within (fun tx -> let tx = session tx e in Engine.remove e ?tx ?pace:(On_disk.pace tx) c selector)
  | Rem _ -> (written t ~ordered:true [ Remove { selector; multi = true } ]).removed

let none = Bson.Document []

let find_and_update ?(sort = none) ?(fields = none) ?(filters = []) ?(upsert = false) ?(after = false) t selector change =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.find_and_update ~sort ~fields ~filters ~upsert ~after (mem tx m.it) selector change
  | Emb (e, c) -> On_disk.find_and_update (e, c) ?tx:(session tx e) ~sort ~fields ~filters ~upsert ~after selector change
  | Rem (db, c, _) ->
    let change = if upsert then Ids.upserted ~filters selector change else change in
    (rem tx db c).find_and_update ~sort ~fields ~filters ~upsert ~after selector change

let find_and_remove ?(sort = none) ?(fields = none) t selector =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.find_and_remove ~sort ~fields (mem tx m.it) selector
  | Emb (e, c) -> On_disk.find_and_remove (e, c) ?tx:(session tx e) ~sort ~fields selector
  | Rem (db, c, _) -> (rem tx db c).find_and_remove ~sort ~fields selector

(* ---- reading ------------------------------------------------------------------------------------------- *)

let find t (q : Backend.query) =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.find (mem tx m.it) q
  | Rem (db, c, _) -> (rem tx db c).all (Find q)
  | Emb (e, c) ->
    let tx = session tx e in
    Engine.find e ?tx ?pace:(On_disk.pace tx) c ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields q.selector

let find_one t (q : Backend.query) = match find t { q with limit = 1 } with [] -> None | d :: _ -> Some d

let iter ?(size = 1000) t (q : Backend.query) f =
  within @@ fun tx ->
  match t with
  | Mem m -> List.iter f (Memory.find (mem tx m.it) q)
  | Rem (db, c, _) -> (rem tx db c).iter (Find q) ~size f
  | Emb (e, c) -> On_disk.iter (e, c) ?tx:(session tx e) ~size q f

let count t selector =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.count (mem tx m.it) selector
  | Rem (db, c, _) -> (rem tx db c).count selector
  | Emb (e, c) -> let tx = session tx e in Engine.count e ?tx ?pace:(On_disk.pace tx) c selector

let estimated_count t =
  match t with Rem (db, c, _) -> within (fun tx -> (rem tx db c).estimated_count ()) | Mem _ | Emb _ -> count t none

(* a pipeline that writes is refused in a transaction, as a server does it *)
let refuse_output tx stages =
  match if Option.is_none tx then [] else List.rev stages with
  | Bson.Document [ ((("$out" | "$merge") as name), _) ] :: _ -> Query.Refused.refuse 263 "%s cannot be used in a transaction" name
  | _ -> ()

let aggregate t stages =
  within @@ fun tx ->
  refuse_output tx stages;
  match t with
  | Mem m -> Minimongo.aggregate ~others:(fun name -> mem tx (m.others name)) (mem tx m.it) stages
  | Rem (db, c, _) -> (rem tx db c).all (Pipeline stages)
  | Emb (e, c) -> let tx = session tx e in Engine.aggregate e ?tx ?pace:(On_disk.pace tx) c stages

let iter_aggregate ?(size = 1000) t stages f =
  match t with
  | Mem _ -> List.iter f (aggregate t stages)
  | Rem (db, c, _) -> within (fun tx -> (rem tx db c).iter (Pipeline stages) ~size f)
  | Emb (e, c) -> within (fun tx -> refuse_output tx stages; On_disk.iter_aggregate (e, c) ?tx:(session tx e) ~size stages f)

let distinct t key selector =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.distinct (mem tx m.it) key selector
  | Rem (db, c, _) -> (rem tx db c).distinct key selector
  | Emb (e, c) -> let tx = session tx e in Engine.distinct e ?tx ?pace:(On_disk.pace tx) c key selector

(* ---- live queries ---------------------------------------------------------------------------------------- *)

let follow t q tell =
  let stop =
    match t with
    | Mem m -> Minimongo.((follow (of_query m.it q) tell).stop)
    | Rem (_, c, _) -> c.observe q tell
    | Emb (e, c) -> Engine.observe e c q tell
  in
  { Backend.stop }

let observe_changes t q ~added ~changed ~removed = follow t q (Observer.by_fields ~added ~changed ~removed)
let observe t q ~added ~changed ~removed = follow t q (Observer.by_document ~added ~changed ~removed)

let watch t f =
  match t with Mem m -> Memory.watch m.it f | Rem (_, c, _) -> { Backend.stop = c.watch f } | Emb (e, c) -> { stop = Engine.watch e c f }

let fence t k = match t with Mem m -> Memory.fence m.it k | Rem (_, c, _) -> c.fence k | Emb (_, c) -> Engine.fence c k

(* ---- indexes and rules ------------------------------------------------------------------------------------- *)

let on_server what f = match Tx.current () with Some tx -> Tx.outside tx what f | None -> f ()

let ensure_index ?partial ?expire_after ?options t ~name ~keys ~unique ~sparse =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.ensure_index ?partial ?expire_after ?options (mem tx m.it) ~name ~keys ~unique ~sparse
  | Rem (_, c, coll) -> on_server (Printf.sprintf "index %s of %s" name coll) (c.ensure_index ?partial ?expire_after ?options ~name ~keys ~unique ~sparse)
  | Emb (e, c) ->
    let tx = session tx e in
    Engine.ensure_index ?partial ?expire_after ?options e ?tx ?pace:(On_disk.pace tx) c ~name ~keys ~unique ~sparse

let drop_index t ~name =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.drop_index (mem tx m.it) ~name
  | Rem (_, c, coll) -> on_server (Printf.sprintf "the end of index %s of %s" name coll) (fun () -> c.drop_index ~name)
  | Emb (e, c) -> Engine.drop_index e ?tx:(session tx e) c ~name

let index_names t =
  within @@ fun tx ->
  match t with Mem m -> Memory.index_names (mem tx m.it) | Rem (_, c, _) -> c.index_names () | Emb (_, c) -> Engine.index_names c

let ensure_validator t validator =
  within @@ fun tx ->
  match t with
  | Mem m -> Memory.ensure_validator (mem tx m.it) validator
  | Rem (_, c, coll) -> on_server ("the validator of " ^ coll) (fun () -> c.ensure_validator validator)
  | Emb (e, c) -> Engine.set_validation e ?tx:(session tx e) c (Option.bind validator (Validation.make ~level:Moderate))

module Files = Gridfs.Make (struct
  type nonrec collection = collection

  let insert = insert
  let insert_many = insert_many
  let update = update
  let remove = remove
  let write = write
  let find_and_update = find_and_update
  let find_and_remove = find_and_remove
  let find = find
  let find_one = find_one
  let iter = iter
  let count = count
  let estimated_count = estimated_count
  let aggregate = aggregate
  let iter_aggregate = iter_aggregate
  let distinct = distinct
  let observe_changes = observe_changes
  let observe = observe
  let watch = watch
  let fence = fence
  let ensure_index = ensure_index
  let drop_index = drop_index
  let index_names = index_names
  let ensure_validator = ensure_validator
end)
