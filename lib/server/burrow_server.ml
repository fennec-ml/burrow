module Role = Role
module Audit = Wire_server.Audit
module Bson_wire = Bson_wire
module Client = Wire_client
module Replication = Replication

type user = { name : string; password : string; roles : Role.t list }

let user ?(roles = [ Role.Root ]) name ~password = { name; password; roles }

module Engine = Burrow.Engine
module Databases = Burrow.Databases

let db_of dbs =
  (module struct
    type coll = Engine.t * Engine.collection

    let engine db = Databases.get dbs db
    let collection ~db ~name = let e = engine db in (e, Engine.collection e name)
    let collection_names ~db = match Databases.find dbs db with Some e -> Engine.collection_names e | None -> []
    let database_names () = Databases.names dbs
    let insert (e, c) d = Engine.insert e c d
    let find (e, c) = Engine.find e c
    let count (e, c) selector = Engine.count e c ~selector
    let explain (e, c) = Engine.explain e c
    let update (e, c) = Engine.update e c
    let remove (e, c) = Engine.remove e c

    let aggregate (e, c) pipeline =
      let nothing = Bson.Document [] in
      let lookup name = Engine.find e (Engine.collection e name) ~selector:nothing ~sort:nothing ~skip:0 ~limit:0 ~fields:nothing in
      Engine.aggregate e c ~lookup pipeline

    let distinct (e, c) key selector = Engine.distinct e c ~key ~selector
    let ensure_index (e, c) = Engine.ensure_index e c
    let drop_index (e, c) = Engine.drop_index e c
    let index_specs (_, c) = Engine.index_specs c
    let drop_collection ~db ~name = Engine.drop_collection (engine db) name
    let oplog_lsn ~db = Engine.oplog_lsn (engine db)
    let oplog_floor ~db = Engine.oplog_floor (engine db)

    let oplog_since ~db ~from_lsn ~limit =
      List.map
        (fun ({ lsn; op; ns; id; doc; _ } : Burrow.Oplog.entry) ->
          Bson.Document
            ([ ("lsn", Bson.Int64 lsn); ("op", Bson.String (Burrow.Oplog.op_str op)); ("ns", Bson.String ns); ("id", id) ]
            @ match doc with Some d -> [ ("o", d) ] | None -> []))
        (Engine.oplog_tail (engine db) ~from_lsn ~limit)
  end : Wire_server.DB)

let seeded = lazy (Mirage_crypto_rng_unix.use_default ())
let loopback = Eio.Net.Ipaddr.V4.loopback

let serve ~sw ~net ?(addr = `Tcp (loopback, Url.default_port)) ?(users = []) ?(read_only = false) ?tls
    ?(max_message_bytes = 48_000_000) ?(max_connections = 1000) ?(audit = ignore) ?slow_ms databases =
  Lazy.force seeded;
  let credentials = Hashtbl.create 8 in
  List.iter
    (fun u ->
      (* drivers refuse any other length of salt for SHA-256 *)
      let salt = Mirage_crypto_rng.generate 28 in
      Hashtbl.replace credentials u.name (Scram.make_credential ~salt ~iterations:15000 ~password:u.password, u.roles))
    users;
  let find name = Hashtbl.find_opt credentials name in
  let module Server = Wire_server.Make ((val db_of databases)) in
  Server.run ~sw ~net ~addr
    { require_auth = users <> [];
      lookup = (fun name -> Option.map fst (find name));
      authorize = (fun name ~write ~db -> match find name with Some (_, roles) -> List.exists (Role.allows ~write ~db) roles | None -> false);
      audit;
      read_only;
      slow_ms;
      max_message_bytes;
      max_connections;
      server_nonce = (fun () -> Base64.encode_string (Mirage_crypto_rng.generate 18));
      tls }

let addr_of_host net (e : Url.endpoint) =
  match Eio.Net.getaddrinfo_stream net e.host ~service:(string_of_int e.port) with
  | addr :: _ -> addr
  | [] -> failwith (Printf.sprintf "%S is not the name or address of this machine" e.host)

let tls_of_files (cert, key) =
  let read what decode file =
    match decode (In_channel.with_open_bin file In_channel.input_all) with
    | Ok v -> v
    | Error (`Msg why) -> failwith (Printf.sprintf "%s is not a %s in PEM: %s" file what why)
  in
  let chain = read "certificate" X509.Certificate.decode_pem_multiple cert in
  let key = read "private key" X509.Private_key.decode_pem key in
  match Tls.Config.server ~certificates:(`Single (chain, key)) () with
  | Ok config -> config
  | Error (`Msg why) -> failwith why

let serve_endpoint ~sw ~net ?audit (e : Url.endpoint) databases =
  let users = match e.login with Some (name, password) -> [ user name ~password ] | None -> [] in
  serve ~sw ~net ~addr:(addr_of_host net e) ~users ~read_only:e.read_only ?tls:(Option.map tls_of_files e.tls) ?audit databases
