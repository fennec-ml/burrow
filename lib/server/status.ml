open Query

(* of the MongoDB that the answers are compared with *)
let version = "8.3.0"
let wire_version = 28
let compatibility = "8.3"
let largest_document = 16 * 1024 * 1024
let largest_batch = 100_000
let started = Unix.gettimeofday ()
let hostname = lazy (Unix.gethostname ())

(* the port is said if it is not the usual one *)
let host (ask : Ask.t) =
  let name = Lazy.force hostname and reached = Lazy.force ask.peer.reached in
  match String.rindex_opt reached ':' with
  | None -> name
  | Some i ->
    let port = String.sub reached i (String.length reached - i) in
    if port = Printf.sprintf ":%d" Url.default_port then name else name ^ port

let version_array =
  Bson.Array (List.map (fun n -> Bson.Int (int_of_string n)) (String.split_on_char '.' version) @ [ Bson.Int 0 ])

let about ask = Bson.doc [ ("host", String (host ask)); ("version", String version); ("gitVersion", String "burrow") ]

let build_info _ =
  Answer.values
    [ ("version", String version); ("gitVersion", String "burrow"); ("modules", Array [ String "burrow" ]); ("allocator", String "ocaml");
      ("javascriptEngine", String "none"); ("versionArray", version_array); ("bits", Int 64); ("debug", Bool false); ("maxBsonObjectSize", Int largest_document);
      ("storageEngines", Array [ String "burrow" ]) ]

let top (ask : Ask.t) =
  let server = ask.server in
  if server.top = None then server.top <- Some (Top.make ());
  Answer.values [ ("totals", Top.bson (Option.get server.top)) ]

(* What the versions of MongoDB do in other ways than each other, Burrow does as this one. *)
let set_compatibility (ask : Ask.t) =
  let wanted = Option.value ~default:"" (Fields.text ask.cmd ask.name) in
  if wanted <> compatibility then Refused.refuse 4926900 "Invalid feature compatibility version value '%s'. Expected one of the following versions: '%s'." wanted compatibility;
  if not (Fields.flag ask.cmd "confirm") then Refused.refuse 7369100 "Please re-run this command with 'confirm: true', though there is nothing to change.";
  []

let host_info ask =
  Answer.values
    [ ("system",
       Bson.doc [ ("currentTime", Answer.now ()); ("hostname", String (host ask)); ("cpuAddrSize", Int 64); ("numCores", Int (Domain.recommended_domain_count ())) ]);
      ("os", Bson.doc [ ("type", String Sys.os_type) ]); ("extra", Bson.doc []) ]

let connection_status (ask : Ask.t) =
  let users, roles, privileges =
    match ask.peer.account with Some a when a.there -> ([ Account.bson a ], List.map Role.bson a.inherited, List.map Privilege.bson a.privileges) | _ -> ([], [], [])
  in
  let info =
    [ ("authenticatedUsers", Bson.Array users); ("authenticatedUserRoles", Array roles) ]
    @ if Fields.flag ask.cmd "showPrivileges" then [ ("authenticatedUserPrivileges", Bson.Array privileges) ] else []
  in
  Answer.values [ ("authInfo", Document info) ]

let fail_point (ask : Ask.t) =
  match ask.server.failing with
  | Some failing -> Failing.configure failing ask.cmd
  | None -> Refused.refuse 59 "no such command: '%s'" ask.name
