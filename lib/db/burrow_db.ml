module Driver = Driver
module Engine = Burrow.Engine
module Validation = Burrow.Validation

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
  | Burrow { dir; db; endpoint; sync } ->
    let databases = Burrow.Databases.at ~sw ~durability:(if sync then Full else No_sync) dir in
    let engine = Burrow.Databases.get databases db in
    (match (endpoint, net) with
     | Some e, Some net -> Burrow_server.serve_endpoint ~sw ~net e databases
     | _ -> ());
    Embedded engine

let connect ~sw ?net address =
  match Url.parse address with Ok url -> connect_to ~sw ?net url | Error why -> invalid_arg (address ^ ": " ^ why)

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
let rem db (c : Driver.collection) = match Tx.current () with Some tx -> c.within (Tx.in_remote tx db) | None -> c.direct

(* the open transaction, if there is one, which this makes part of it *)
let session e = Option.map (fun tx -> Tx.in_engine tx e) (Tx.current ())
let writing m = Option.iter (fun tx -> Tx.touch tx m) (Tx.current ())

(* the id is made here, so that it is the same kind everywhere, and finds the document again as a string *)
let insert t d =
  let id, d =
    match Bson.get d "_id" with
    | Some id -> (Query.Diff.id_to_string id, d)
    | None ->
      let id = Query.Id.random_id () in
      (id, Bson.Document (("_id", Bson.String id) :: Bson.fields d))
  in
  (match t with
   | Mem m -> writing m.it; ignore (Minimongo.insert m.it d)
   | Rem (db, c, _) -> (rem db c).insert d
   | Emb (e, c) -> ignore (Engine.insert e ?tx:(session e) c d));
  id

let update t ~multi ~upsert ?filters selector change =
  match t with
  | Mem m -> writing m.it; Minimongo.update m.it ~multi ~upsert ?filters selector change
  | Rem (db, c, _) -> (rem db c).update ~multi ~upsert ?filters selector change
  | Emb (e, c) ->
    let r = Engine.update e ?tx:(session e) c ~multi ~upsert ?filters selector change in
    if r.upserted = None then r.matched else 1

let remove t selector =
  match t with
  | Mem m -> writing m.it; Minimongo.remove m.it selector
  | Rem (db, c, _) -> (rem db c).remove selector
  | Emb (e, c) -> Engine.remove e ?tx:(session e) c selector

let find t (q : Backend.query) =
  match t with
  | Mem m -> Memory.find m.it q
  | Rem (db, c, _) -> (rem db c).find q
  | Emb (e, c) -> Engine.find e ?tx:(session e) c ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields q.selector

let find_one t (q : Backend.query) = match find t { q with limit = 1 } with [] -> None | d :: _ -> Some d

let iter ?(size = 1000) t (q : Backend.query) f =
  match t with
  | Mem _ -> List.iter f (find t q)
  | Rem (db, c, _) -> (rem db c).iter q ~size f
  | Emb _ when Tx.current () <> None -> List.iter f (find t q)
  | Emb (e, c) ->
    let cursor = Engine.cursor e ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields c q.selector in
    let rec go () =
      List.iter f (Engine.next cursor size);
      if not (Engine.at_end cursor) then go ()
    in
    go ()

let count t selector =
  match t with
  | Mem m -> Memory.count m.it selector
  | Rem (db, c, _) -> (rem db c).count selector
  | Emb (e, c) -> Engine.count e ?tx:(session e) c selector

let aggregate t stages =
  match t with
  | Mem m -> Minimongo.aggregate ~others:(fun name -> let c = m.others name in writing c; c) m.it stages
  | Rem (db, c, _) -> (rem db c).aggregate stages
  | Emb (e, c) -> Engine.aggregate e ?tx:(session e) c stages

let distinct t key selector =
  match t with
  | Mem m -> Memory.distinct m.it key selector
  | Rem (db, c, _) -> (rem db c).distinct key selector
  | Emb (e, c) -> Engine.distinct e ?tx:(session e) c key selector

let observe_changes t q ~added ~changed ~removed =
  match t with
  | Mem m -> Memory.observe_changes m.it q ~added ~changed ~removed
  | Rem (_, c, _) -> c.observe_changes q ~added ~changed ~removed
  | Emb (e, c) -> { Backend.stop = Engine.observe_changes e c q ~added ~changed ~removed }

let fence t k = match t with Mem m -> Memory.fence m.it k | Rem (_, c, _) -> c.fence k | Emb (_, c) -> Engine.fence c k

let on_server what f = match Tx.current () with Some tx -> Tx.outside tx what f | None -> f ()

let ensure_index ?partial ?expire_after t ~name ~keys ~unique ~sparse =
  match t with
  | Mem m -> writing m.it; Memory.ensure_index ?partial ?expire_after m.it ~name ~keys ~unique ~sparse
  | Rem (_, c, coll) ->
    let ensure = c.ensure_index ?partial ?expire_after ~name ~keys ~unique ~sparse in
    if in_transaction () && List.mem name (c.index_names ()) then ensure () else on_server (Printf.sprintf "index %s of %s" name coll) ensure
  | Emb (e, c) -> Engine.ensure_index ?partial ?expire_after e ?tx:(session e) c ~name ~keys ~unique ~sparse

let drop_index t ~name =
  match t with
  | Mem m -> writing m.it; Memory.drop_index m.it ~name
  | Rem (_, c, coll) -> on_server (Printf.sprintf "the end of index %s of %s" name coll) (fun () -> c.drop_index ~name)
  | Emb (e, c) -> Engine.drop_index e ?tx:(session e) c ~name

let index_names = function Mem m -> Memory.index_names m.it | Rem (_, c, _) -> c.index_names () | Emb (_, c) -> Engine.index_names c

let ensure_validator t validator =
  match t with
  | Mem m -> writing m.it; Memory.ensure_validator m.it validator
  | Rem (_, c, coll) -> on_server ("the validator of " ^ coll) (fun () -> c.ensure_validator validator)
  | Emb (e, c) -> Engine.set_validation e ?tx:(session e) c (Option.bind validator (Validation.make ~level:Moderate))

module Files = Gridfs.Make (struct
  type nonrec collection = collection

  let insert = insert
  let update = update
  let remove = remove
  let find = find
  let find_one = find_one
  let iter = iter
  let count = count
  let aggregate = aggregate
  let distinct = distinct
  let observe_changes = observe_changes
  let fence = fence
  let ensure_index = ensure_index
  let drop_index = drop_index
  let index_names = index_names
  let ensure_validator = ensure_validator
end)
