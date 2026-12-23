open Query

let one (ask : Ask.t) (peer : Peer.t) (doing : Peer.doing) =
  let since = Running.since doing.running in
  let took = Unix.gettimeofday () -. since in
  let name, target = match doing.command with Document ((name, String coll) :: _) -> (name, coll) | Document ((name, _) :: _) -> (name, "$cmd." ^ name) | _ -> ("", "$cmd") in
  let op = match name with "find" -> "query" | "getMore" -> "getmore" | "insert" | "update" -> name | "delete" -> "remove" | _ -> "command" in
  let session = match doing.session with Some key -> [ ("lsid", Bson.doc [ ("id", Session.id key) ]) ] | None -> [] in
  let user = match peer.user with Some user -> [ ("effectiveUsers", Bson.Array [ Bson.doc [ ("user", String user); ("db", String "admin") ] ]) ] | None -> [] in
  Bson.Document
    ([ ("type", Bson.str "op"); ("host", String (Status.host ask)); ("desc", String (Printf.sprintf "conn%d" peer.number)); ("connectionId", Int peer.number);
       ("client", String peer.address) ]
    @ (match peer.program with Some program -> [ ("clientMetadata", program) ] | None -> [])
    @ [ ("active", Bson.Bool true); ("currentOpTime", Answer.now ()) ]
    @ user @ session
    @ [ ("opid", Bson.Int (Running.id doing.running)); ("secs_running", Int64 (Int64.of_float took)); ("microsecs_running", Int64 (Int64.of_float (took *. 1e6)));
        ("op", String op); ("ns", String (doing.db ^ "." ^ target)); ("command", doing.command) ])

let mine (ask : Ask.t) (peer : Peer.t) = peer.owner = ask.peer.owner || Peer.may ask.peer ~write:true ~db:"admin"

let in_progress (ask : Ask.t) =
  Hashtbl.fold (fun _ (peer : Peer.t) all -> match peer.doing with Some doing when mine ask peer -> one ask peer doing :: all | _ -> all) ask.server.peers []

let current (ask : Ask.t) =
  let own = [ "currentOp"; "comment"; "$all"; "$ownOps"; "$db"; "lsid"; "$clusterTime"; "$readPreference"; "maxTimeMS" ] in
  let filter = Bson.Document (List.filter (fun (name, _) -> not (List.mem name own)) (Bson.fields ask.cmd)) in
  Answer.values [ ("inprog", Array (List.filter (Matcher.matches (Matcher.compile filter)) (in_progress ask))) ]

let kill_fields = Fields.[ ("op", Any) ]

let kill (ask : Ask.t) =
  let id =
    match Bson.get ask.cmd "op" with
    | None -> Refused.refuse 4 "Did not provide \"op\" field"
    | Some v -> ( match Fields.whole v with Some id -> id | None -> Refused.refuse 14 "Expected \"op\" to be a number")
  in
  let kill _ (peer : Peer.t) =
    match peer.doing with
    | Some doing when Running.id doing.running = id && mine ask peer -> Running.end_ doing.running 11601 "operation was interrupted"
    | _ -> ()
  in
  Hashtbl.iter kill ask.server.peers;
  Answer.values [ ("info", String "attempting to kill op") ]
