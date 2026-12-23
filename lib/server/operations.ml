open Query

let one (ask : Ask.t) (peer : Peer.t) (doing : Peer.doing) =
  let since = Running.since doing.running in
  let took = Unix.gettimeofday () -. since in
  let name, target = match doing.command with Document ((name, String coll) :: _) -> (name, coll) | Document ((name, _) :: _) -> (name, "$cmd." ^ name) | _ -> ("", "$cmd") in
  let op = match name with "find" -> "query" | "getMore" -> "getmore" | "insert" | "update" -> name | "delete" -> "remove" | _ -> "command" in
  let session = match doing.session with Some key -> [ ("lsid", Bson.doc [ ("id", Session.id key) ]) ] | None -> [] in
  let user = match peer.account with Some a -> [ ("effectiveUsers", Bson.Array [ Account.bson a ]) ] | None -> [] in
  Bson.Document
    ([ ("type", Bson.str "op"); ("host", String (Status.host ask)); ("desc", String (Printf.sprintf "conn%d" peer.number)); ("connectionId", Int peer.number);
       ("client", String peer.address) ]
    @ (match peer.program with Some program -> [ ("clientMetadata", program) ] | None -> [])
    @ [ ("active", Bson.Bool true); ("currentOpTime", Answer.now ()) ]
    @ user @ session
    @ [ ("opid", Bson.Int (Running.id doing.running)); ("secs_running", Int64 (Int64.of_float took)); ("microsecs_running", Int64 (Int64.of_float (took *. 1e6)));
        ("op", String op); ("ns", String (doing.db ^ "." ^ target)); ("command", doing.command) ])

let mine (ask : Ask.t) (peer : Peer.t) = peer.owner = ask.peer.owner

let in_progress (ask : Ask.t) ~all =
  let one _ (peer : Peer.t) found = match peer.doing with Some doing when all || mine ask peer -> one ask peer doing :: found | _ -> found in
  Hashtbl.fold one ask.server.peers []

let current (ask : Ask.t) =
  let own = [ "currentOp"; "comment"; "$all"; "$ownOps"; "$db"; "lsid"; "$clusterTime"; "$readPreference"; "maxTimeMS" ] in
  let filter = Bson.Document (List.filter (fun (name, _) -> not (List.mem name own)) (Bson.fields ask.cmd)) in
  Answer.values [ ("inprog", Array (List.filter (Matcher.matches (Matcher.compile filter)) (in_progress ask ~all:(not (Fields.flag ask.cmd "$ownOps"))))) ]

let kill_fields = Fields.[ ("op", Any) ]

let named (ask : Ask.t) =
  let id =
    match Bson.get ask.cmd "op" with
    | None -> Refused.refuse 4 "Did not provide \"op\" field"
    | Some v -> ( match Fields.whole v with Some id -> id | None -> Refused.refuse 14 "Expected \"op\" to be a number")
  in
  let one _ (peer : Peer.t) found = match peer.doing with Some doing when Running.id doing.running = id -> Some (peer, doing) | _ -> found in
  Hashtbl.fold one ask.server.peers None

let is_own ask = match named ask with Some (peer, _) -> mine ask peer | None -> false

let kill (ask : Ask.t) =
  Option.iter (fun (_, (doing : Peer.doing)) -> Running.end_ doing.running 11601 "operation was interrupted") (named ask);
  Answer.values [ ("info", String "attempting to kill op") ]
