open Query

(* a random UUID, version 4 *)
let uuid () =
  let b = Bytes.of_string (Mirage_crypto_rng.generate 16) in
  let mark at ~keep ~set = Bytes.set_uint8 b at (Bytes.get_uint8 b at land keep lor set) in
  mark 6 ~keep:0x0f ~set:0x40;
  mark 8 ~keep:0x3f ~set:0x80;
  Bytes.to_string b

let start (ask : Ask.t) =
  let id : Bson.t = Binary { subtype = 4; data = uuid () } in
  ignore (Session.get ask.server.sessions (Session.key ~owner:ask.peer.owner id));
  Answer.values [ ("id", Bson.doc [ ("id", id) ]); ("timeoutMinutes", Int (int_of_float Session.lifetime / 60)) ]

let id_fields = Fields.make ~needed:[ "id" ] [ ("id", Uuid); ("uid", Any) ]

(* the sessions that a command lists, all of which are of who asks *)
let keys (ask : Ask.t) =
  let key v = Session.key ~owner:ask.peer.owner (Option.value ~default:Bson.Null (Bson.get v "id")) in
  List.map key (Fields.list ask.cmd ask.name)

let end_ (ask : Ask.t) = Server.end_sessions ask.server (keys ask); []
let refresh (ask : Ask.t) = List.iter (Session.use ask.server.sessions) (keys ask); []

(* what is under way in them ends as well *)
let kill_all (ask : Ask.t) which =
  let kill _ (peer : Peer.t) =
    match peer.doing with
    | Some { session = Some key; running; _ } when which key && running != ask.running -> Running.end_ running 11601 "operation was interrupted"
    | _ -> ()
  in
  Hashtbl.iter kill ask.server.peers;
  let known = Hashtbl.fold (fun key _ all -> key :: all) (Session.table ask.server.sessions) [] in
  Server.end_sessions ask.server (List.filter (fun key -> Pace.step (); which key) known)

let kill (ask : Ask.t) =
  let own key = Session.owner_of key = ask.peer.owner in
  let which = match keys ask with [] -> own | keys -> Named.among keys in
  kill_all ask which;
  []

(* ---- the end of a transaction --------------------------------------------------------------------------------- *)

let ends (ask : Ask.t) ~verb f =
  match (ask.session, Fields.long ask.cmd "txnNumber") with
  | Some key, Some number when Fields.there ask.cmd "autocommit" ->
    if Fields.there ask.cmd "startTransaction" then Refused.refuse 263 "Cannot start a transaction with %s" verb;
    let s = Session.get ask.server.sessions key in
    Eio.Mutex.use_ro s.lock (fun () -> f key s number)
  | _ -> Refused.refuse 125 "%s must be run within a transaction" ask.name

(* The answer to a commit can be lost, and then it comes again; also after this process was started anew. *)
let committed_before (ask : Ask.t) key (s : Session.t) number =
  match s.last with
  | Committed dbs -> if s.number = number then Some dbs else None
  | Unknown ->
    let in_there (name, engine) = match Retries.look engine ~session:key () with Some (n, Transaction) when n = number -> Some [ name ] | _ -> None in
    List.find_map in_there (Burrow.Databases.all ask.server.databases)
  | Written | Open _ | Aborted -> None

let shown key = Bson.doc [ ("id", Session.id key); ("uid", Binary { subtype = 0; data = Session.owner_of key }) ]

let commit (ask : Ask.t) =
  ends ask ~verb:"a commit" (fun key s number ->
      let is_there name =
        match Option.map (fun engine -> Retries.look engine ~session:key ()) (Server.find ask.server name) with
        | Some (Some (n, Transaction)) -> n = number
        | _ -> false
      in
      let commit () =
        let by = Bson.doc [ ("txnNumber", Int64 number); ("lsid", shown key) ] and note e tx = Retries.remember e tx ~session:key number Transaction in
        let t = Session.open_transaction s number ask.cmd in
        let dbs = Transaction.safe_by t in
        Frozen.wait ask.server.frozen ask.running;
        match Transaction.commit t ask.running ~by ~note with
        | () -> (dbs, true)
        | exception Burrow.Store.Disk_failed _ when List.exists is_there dbs -> (dbs, false)
      in
      let dbs, is_safe = match committed_before ask key s number with Some dbs -> (dbs, false) | None -> commit () in
      Session.ended s number (Committed dbs);
      if is_safe then [] else Answer.values (Concerns.waited_in_vain ask.server dbs))

let committed (ask : Ask.t) =
  match Option.bind ask.session (Session.find ask.server.sessions) with Some { last = Committed dbs; _ } -> dbs | _ -> []

let abort (ask : Ask.t) =
  ends ask ~verb:"an abort" (fun _ s number ->
      Transaction.abort (Session.open_transaction s number ask.cmd) "the transaction has been aborted";
      Session.ended s number Aborted;
      [])

(* ---- those of others -------------------------------------------------------------------------------------- *)

let user_fields = Fields.make ~needed:[ "user"; "db" ] [ ("user", Text); ("db", Text) ]

let owner d = Session.owner (Option.map (Account.shown ~db:(Option.value ~default:"" (Fields.text d "db"))) (Fields.text d "user"))

let kill_users (ask : Ask.t) =
  let which = match List.map owner (Fields.list ask.cmd ask.name) with [] -> Fun.const true | owners -> let hers = Named.among owners in fun key -> hers (Session.owner_of key) in
  kill_all ask which;
  []

let pattern_fields =
  Fields.(make [ ("lsid", Part (make ~needed:[ "id"; "uid" ] [ ("id", Any); ("uid", Any) ])); ("uid", Any); ("users", Each (Part user_fields)); ("roles", List) ])

let kill_patterns (ask : Ask.t) =
  let matches key p =
    Pace.step ();
    match (Fields.object_opt p "lsid", Bson.get p "uid") with
    | Some lsid, _ -> Bson.get lsid "id" = Some (Session.id key)
    | None, Some (Binary { data; _ }) -> data = Session.owner_of key
    | None, _ -> ( match Fields.list p "users" with [] -> true | users -> List.exists (fun d -> owner d = Session.owner_of key) users)
  in
  let patterns = Fields.list ask.cmd ask.name in
  if List.exists (fun p -> Fields.list p "roles" <> []) patterns then Ask.refuse_option "roles";
  kill_all ask (fun key -> patterns = [] || List.exists (matches key) patterns);
  []

let listed (ask : Ask.t) ~all ~users =
  let theirs = Named.among (if users = [] then [ ask.peer.owner ] else List.map owner users) and known = Session.table ask.server.sessions in
  let one (key, used) =
    Pace.step ();
    if all || theirs (Session.owner_of key) then Some (Bson.doc [ ("_id", shown key); ("lastUse", Date (Int64.of_float (used *. 1000.))) ])
    else None
  in
  (* that in which this is asked is in use as well *)
  let asking = match ask.session with Some key when not (Hashtbl.mem known key) -> [ (key, Unix.gettimeofday ()) ] | _ -> [] in
  List.filter_map one (Hashtbl.fold (fun key (s : Session.t) all -> (key, s.used) :: all) known asking)
