module Driver = Driver
module Engine = Burrow.Engine

type tier =
  | Memory of (string, Minimongo.t) Hashtbl.t * Mutex.t
  | Embedded of Engine.t
  | Remote of Driver.database

type t = tier

type collection =
  | Mem of Minimongo.t
  | Emb of Engine.t * Engine.collection
  | Rem of Driver.database * Driver.collection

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

let created_in_transaction name =
  failwith
    (Printf.sprintf
       "the collection %S is new, and a transaction that has already read or written cannot create one: open it before the \
        transaction begins"
       name)

let collection t name =
  match t with
  | Memory (all, lock) ->
    Mem
      (Mutex.protect lock (fun () ->
           match Hashtbl.find_opt all name with
           | Some c -> c
           | None ->
             let c = Minimongo.create () in
             Hashtbl.replace all name c;
             c))
  | Remote db -> Rem (db, db.collection name)
  | Embedded e -> (
    match Engine.collection_opt e name with
    | Some c -> Emb (e, c)
    | None -> if Tx.holds e then created_in_transaction name else Emb (e, Engine.collection e name))

let transaction = Tx.run
let on_commit = Tx.on_commit
let rem db (c : Driver.collection) = match Tx.current () with Some tx -> c.within (Tx.in_remote tx db) | None -> c.direct

(* the engine's operations take a session or the engine itself *)
let emb e ~plain ~within = match Tx.current () with Some tx -> within (Tx.in_engine tx e) | None -> plain e
let writing m = match Tx.current () with Some tx -> Tx.touch tx m | None -> ()

module Mini = Backend.Mini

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
   | Mem m -> writing m; ignore (Mini.insert m d)
   | Rem (db, c) -> (rem db c).insert d
   | Emb (e, c) -> ignore (emb e ~plain:(fun e -> Engine.insert e c d) ~within:(fun s -> Engine.insert_in s c d)));
  id

let update t ~multi ~upsert selector change =
  match t with
  | Mem m -> writing m; Mini.update m ~multi ~upsert selector change
  | Rem (db, c) -> (rem db c).update ~multi ~upsert selector change
  | Emb (e, c) ->
    emb e
      ~plain:(fun e -> Engine.update e c ~multi ~upsert selector change)
      ~within:(fun s -> Engine.update_in s c ~multi ~upsert selector change)

let remove t selector =
  match t with
  | Mem m -> writing m; Mini.remove m selector
  | Rem (db, c) -> (rem db c).remove selector
  | Emb (e, c) -> emb e ~plain:(fun e -> Engine.remove e c selector) ~within:(fun s -> Engine.remove_in s c selector)

let find t (q : Backend.query) =
  match t with
  | Mem m -> Mini.find m q
  | Rem (db, c) -> (rem db c).find q
  | Emb (e, c) ->
    let { Backend.selector; sort; skip; limit; fields } = q in
    emb e
      ~plain:(fun e -> Engine.find e c ~selector ~sort ~skip ~limit ~fields)
      ~within:(fun s -> Engine.find_in s c ~selector ~sort ~skip ~limit ~fields)

let find_one t (q : Backend.query) =
  match t with
  | Mem m -> Mini.find_one m q
  | Rem (db, c) -> (rem db c).find_one q
  | Emb (e, c) ->
    let { Backend.selector; sort; skip; fields; _ } = q in
    emb e
      ~plain:(fun e -> Engine.find_one e c ~selector ~sort ~skip ~fields)
      ~within:(fun s -> Engine.find_one_in s c ~selector ~sort ~skip ~fields)

let count t selector =
  match t with
  | Mem m -> Mini.count m selector
  | Rem (db, c) -> (rem db c).count selector
  | Emb (e, c) -> emb e ~plain:(fun e -> Engine.count e c ~selector) ~within:(fun s -> Engine.count_in s c ~selector)

let aggregate t ?(lookup = fun _ -> []) stages =
  match t with
  | Mem m -> Mini.aggregate m ~lookup stages
  | Rem (db, c) -> (rem db c).aggregate stages
  | Emb (e, c) ->
    emb e ~plain:(fun e -> Engine.aggregate e c ~lookup stages) ~within:(fun s -> Engine.aggregate_in s c ~lookup stages)

let distinct t key selector =
  match t with
  | Mem m -> Mini.distinct m key selector
  | Rem (db, c) -> (rem db c).distinct key selector
  | Emb (e, c) ->
    emb e ~plain:(fun e -> Engine.distinct e c ~key ~selector) ~within:(fun s -> Engine.distinct_in s c ~key ~selector)

let observe_changes t (q : Backend.query) ~added ~changed ~removed =
  match t with
  | Mem m -> Mini.observe_changes m q ~added ~changed ~removed
  | Rem (_, c) -> c.observe_changes q ~added ~changed ~removed
  | Emb (e, c) ->
    let { Backend.selector; sort; skip; limit; fields } = q in
    { Backend.stop = Engine.observe_changes e c ~selector ~sort ~skip ~limit ~fields ~added ~changed ~removed }

let fence t k = match t with Mem m -> Mini.fence m k | Rem (_, c) -> c.fence k | Emb (e, c) -> Engine.fence e c k

let ensure_index t ~name ~keys ~unique ~sparse =
  match t with
  | Mem m -> Mini.ensure_index m ~name ~keys ~unique ~sparse
  | Rem (_, c) -> c.ensure_index ~name ~keys ~unique ~sparse
  | Emb (e, c) -> Engine.ensure_index e c ~name ~keys ~unique ~sparse

let drop_index t ~name =
  match t with Mem m -> Mini.drop_index m ~name | Rem (_, c) -> c.drop_index ~name | Emb (e, c) -> Engine.drop_index e c ~name

let index_names = function Mem m -> Mini.index_names m | Rem (_, c) -> c.index_names () | Emb (_, c) -> Engine.index_names c

let ensure_validator t validator =
  match t with
  | Mem m -> Mini.ensure_validator m validator
  | Rem (_, c) -> c.ensure_validator validator
  | Emb (e, c) -> Engine.set_validator e c validator
