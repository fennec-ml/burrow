open Burrow
open Query

let refuse_place fmt = Refused.refuse 73 fmt

(* ---- a collection --------------------------------------------------------------------------------------- *)

let stats_fields =
  Fields.(
    make
      [ ("latencyStats", Part (make [ ("histograms", Flag) ])); ("storageStats", Part (make ~others:true [ ("scale", Number) ])); ("count", Object);
        ("queryExecStats", Object) ])

let is_object name code = function
  | Bson.Document _ -> ()
  | v -> Refused.refuse code "%s must take a nested object but found: %s: %s" name name (Message.value v)

let collection_stats (ask : Ask.t) name spec =
  is_object "$collStats" 5447000 spec;
  Fields.check_all stats_fields "$collStats" spec;
  let ns = Ask.namespace ask name in
  let size = lazy (Batches.during (Batches.command "aggregate" ns) (fun () -> Sizes.of_ ask name)) in
  let part what of_ = match Fields.object_opt spec what with None -> [] | Some options -> [ (what, of_ options) ] in
  let of_size what of_ options =
    match Lazy.force size with
    | Some size -> of_ options size
    | None -> Refused.refuse 26 "Unable to retrieve %s in $collStats stage :: caused by :: Collection [%s] not found." what ns
  in
  let storage = of_size "storageStats" (fun options t -> Bson.Document (Sizes.of_collection ~scale:(Sizes.scale options) t)) in
  let counted options (t : Sizes.t) =
    if options <> Bson.Document [] then Refused.refuse 31170 "expected an empty object, but got %s" (Message.value options);
    Bson.Int t.sizes.documents
  in
  let count = of_size "count" counted in
  let scans _ =
    let long n = Bson.Int64 (Int64.of_int n) and collection = Option.fold ~none:"" ~some:(fun (_, c) -> Engine.uuid c) (Ask.existing ask name) in
    let { Index_uses.total; tails } = Index_uses.none_of_them ask.server.uses ~collection in
    Bson.doc [ ("collectionScans", Bson.doc [ ("total", long total); ("nonTailable", long (total - tails)) ]) ]
  in
  Bson.Document
    ([ ("ns", Bson.str ns); ("host", String (Status.host ask)); ("localTime", Answer.now ()) ]
    @ part "latencyStats" (fun _ -> Top.latencies (Server.timed ask.server) ns) @ part "storageStats" storage @ part "count" count @ part "queryExecStats" scans)

let index_stats (ask : Ask.t) name spec =
  if spec <> Bson.Document [] then Refused.refuse 28803 "The $indexStats stage specification must be an empty object";
  let one c spec =
    let name = Option.value ~default:"" (Bson.get_string spec "name") in
    let { Index_uses.ops; since } = Index_uses.of_ ask.server.uses ~collection:(Engine.uuid c) name in
    let accesses = Bson.doc [ ("ops", Int64 (Int64.of_int ops)); ("since", Date (Int64.of_float (since *. 1000.))) ] in
    let building = if List.mem name (Indexes.unfinished c) then [ ("building", Bson.Bool true) ] else [] in
    Bson.doc ([ ("name", Bson.String name); ("key", Option.get (Bson.get spec "key")); ("host", String (Status.host ask)); ("accesses", accesses); ("spec", spec) ] @ building)
  in
  (* that of a clustered collection is the documents themselves *)
  let is_index spec = not (Fields.flag spec "clustered") in
  match Ask.existing ask name with Some (_, c) -> List.map (one c) (List.filter is_index (Indexes.described c)) | None -> []

(* a plan is made in no time, and none is kept *)
let plan_stats ask name spec =
  is_object "$planCacheStats" 28714 spec;
  let unknown (field, _) = if field <> "allHosts" then Refused.refuse 9 "$planCacheStats parameters object may contain only 'allHosts' field. Found: %s" field in
  List.iter unknown (Bson.fields spec);
  if Ask.existing ask name = None then Refused.refuse 50933 "collection '%s' does not exist" (Ask.namespace ask name)

(* ---- the server ------------------------------------------------------------------------------------------- *)

let operation_flags = [ "allUsers"; "idleConnections"; "idleSessions"; "localOps"; "truncateOps"; "idleCursors"; "targetAllNodes" ]

let operations (ask : Ask.t) spec =
  if ask.db <> "admin" then refuse_place "$currentOp must be run against the 'admin' database with {aggregate: 1}";
  let check (name, v) =
    if not (List.mem name operation_flags) then Refused.refuse 40415 "BSON field '$currentOp.%s' is an unknown field." name;
    match v with
    | Bson.Bool _ -> ()
    | v -> Refused.refuse 14 "The '%s' parameter of the $currentOp stage must be a boolean value, but found: %s" name (Schema.type_name v)
  in
  (match spec with
   | Bson.Document options -> List.iter check options
   | v -> Refused.refuse 14 "$currentOp options must be specified in an object, but found: %s" (Schema.type_name v));
  Operations.in_progress ask ~all:(Fields.flag spec "allUsers") ~connections:(Fields.flag spec "idleConnections")
    ~sessions:(Bson.get spec "idleSessions" <> Some (Bool false)) ~cursors:(Fields.flag spec "idleCursors")

let session_fields = Fields.(make [ ("users", Each (Part Sessions.user_fields)); ("allUsers", Flag) ])

let sessions ask name spec =
  is_object name 14 spec;
  Fields.check_all session_fields name spec;
  let all = Fields.flag spec "allUsers" and users = Fields.list spec "users" in
  if all && users <> [] then Refused.refuse 12 "%s may not specify {allUsers:true} and {users:[...]} at the same time" name;
  Sessions.listed ask ~all ~users

(* ---- all of them --------------------------------------------------------------------------------------------- *)

(* the stages of a view come before it *)
let of_the_collection ask stage name =
  match Ask.existing ask name with
  | Some (_, c) when Engine.is_view c -> Refused.refuse 40602 "%s is only valid as the first stage in a pipeline" stage
  | _ -> ()

let of_ (ask : Ask.t) ~vars collection stages =
  match (stages, collection) with
  | Bson.Document [ ("$documents", _) ] :: _, Some _ ->
    refuse_place "'$documents' can only be run with database or cluster-level aggregation {aggregate: 1}"
  | Document [ ("$documents", docs) ] :: rest, None -> Some (Aggregate.documents ~vars docs, rest)
  | Document [ ("$currentOp", _) ] :: _, Some _ -> refuse_place "$currentOp must be run against the 'admin' database with {aggregate: 1}"
  | Document [ ("$currentOp", spec) ] :: rest, None -> Some (List.to_seq (operations ask spec), rest)
  | Document [ ("$listLocalSessions", _) ] :: _, Some _ -> refuse_place "$listLocalSessions must be run against the database with {aggregate: 1}, not a collection"
  | Document [ ("$listLocalSessions", spec) ] :: rest, None -> Some (List.to_seq (sessions ask "$listLocalSessions" spec), rest)
  | Document [ ("$listSessions", spec) ] :: rest, Some "system.sessions" when ask.db = "config" -> Some (List.to_seq (sessions ask "$listSessions" spec), rest)
  | Document [ ("$listSessions", _) ] :: _, _ -> refuse_place "$listSessions may only be run against config.system.sessions"
  | Document [ ("$collStats", spec) ] :: rest, Some name -> Some (Seq.return (collection_stats ask name spec), rest)
  | Document [ (("$indexStats" as stage), spec) ] :: rest, Some name -> of_the_collection ask stage name; Some (List.to_seq (index_stats ask name spec), rest)
  | Document [ (("$planCacheStats" as stage), spec) ] :: rest, Some name -> of_the_collection ask stage name; plan_stats ask name spec; Some (Seq.empty, rest)
  | Document [ ("$listSearchIndexes", _) ] :: _, _ -> Indexes.search ask
  | Document [ ("$geoNear", _) ] :: _, Some name when Ask.existing ask name = None ->
    Refused.refuse 26 "$geoNear needs a collection to run, but %s does not exist" (Ask.namespace ask name)
  | _ -> None
