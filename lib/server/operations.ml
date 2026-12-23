open Query

let kind = function "find" -> "query" | "getMore" -> "getmore" | ("insert" | "update") as name -> name | "delete" -> "remove" | _ -> "command"

let of_doing ({ running; db; command; session } : Peer.doing) =
  let took = Unix.gettimeofday () -. Running.since running in
  let name, target = match command with Document ((name, String coll) :: _) -> (name, coll) | Document ((name, _) :: _) -> (name, "$cmd." ^ name) | _ -> ("", "$cmd") in
  let session = match session with Some key -> [ ("lsid", Bson.doc [ ("id", Session.id key) ]) ] | None -> [] in
  session
  @ [ ("opid", Bson.Int (Running.id running)); ("secs_running", Int64 (Int64.of_float took)); ("microsecs_running", Int64 (Int64.of_float (took *. 1e6)));
      ("op", String (kind name)); ("ns", String (db ^ "." ^ target)); ("command", command) ]

let one (ask : Ask.t) (peer : Peer.t) =
  let program = match peer.program with Some program -> [ ("clientMetadata", program) ] | None -> [] in
  let users = match peer.account with Some a -> [ ("effectiveUsers", Bson.Array [ Account.bson a ]) ] | None -> [] in
  let now = Query.Date_text.iso (Int64.of_float (Unix.gettimeofday () *. 1000.)) in
  Bson.Document
    ([ ("type", Bson.str "op"); ("host", String (Status.host ask)); ("desc", String (Printf.sprintf "conn%d" peer.number)); ("connectionId", Int peer.number);
       ("client", String peer.address) ]
    @ program
    @ [ ("active", Bson.Bool (peer.doing <> None)); ("currentOpTime", String now) ]
    @ users
    @ Option.fold ~none:[] ~some:of_doing peer.doing)

let mine (ask : Ask.t) (peer : Peer.t) = peer.owner = ask.peer.owner

let in_progress (ask : Ask.t) ~all ~idle =
  let one _ (peer : Peer.t) found = if (all || mine ask peer) && (idle || peer.doing <> None) then one ask peer :: found else found in
  Hashtbl.fold one ask.server.peers []

let current (ask : Ask.t) =
  let own = [ "currentOp"; "comment"; "$all"; "$ownOps"; "$db"; "lsid"; "$clusterTime"; "$readPreference"; "maxTimeMS" ] in
  let filter = Matcher.compile (Document (List.filter (fun (name, _) -> not (List.mem name own)) (Bson.fields ask.cmd))) in
  let found = in_progress ask ~all:(not (Fields.flag ask.cmd "$ownOps")) ~idle:(Fields.flag ask.cmd "$all") in
  Answer.values [ ("inprog", Array (List.filter (Matcher.matches filter) found)) ]

let kill_fields = Fields.[ ("op", Any) ]

let named (ask : Ask.t) =
  let id =
    match Bson.get ask.cmd "op" with
    | None -> Refused.refuse 4 "Did not provide \"op\" field"
    | Some v -> (
      match (Fields.whole v, Bson.as_float v) with
      | None, _ | _, None -> Refused.refuse 14 "Expected \"op\" to be a number"
      | Some id, Some f when Float.is_integer f || f = float_of_int id ->
        if id < -0x80000000 || id > 0xffffffff then Refused.refuse 26823 "invalid op : %d. Op ID cannot be represented with 32 bits" id;
        id
      | _ -> Refused.refuse 2 "Expected field \"op\" to have a value exactly representable as a 64-bit integer, but found op: %s" (Bson.to_string v))
  in
  let one _ (peer : Peer.t) found = match peer.doing with Some doing when Running.id doing.running = id -> Some (peer, doing) | _ -> found in
  Hashtbl.fold one ask.server.peers None

let is_own ask = match named ask with Some (peer, _) -> mine ask peer | None -> false

let kill (ask : Ask.t) =
  Option.iter (fun (_, (doing : Peer.doing)) -> Running.end_ doing.running 11601 "operation was interrupted") (named ask);
  Answer.values [ ("info", String "attempting to kill op") ]
