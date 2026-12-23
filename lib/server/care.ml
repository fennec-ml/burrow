open Burrow
open Query

let in_a_set (ask : Ask.t) = ask.server.replica_set <> None

(* ---- what to do ---------------------------------------------------------------------------------------------- *)

type mode = Look | Repair | Adjust

let check_options (ask : Ask.t) =
  let there = Fields.flag ask.cmd in
  let refuse_together (one, other) =
    if there one && there other then
      Refused.refuse 72 "Running the validate command with both { %s: true } and { %s: true } is not supported." one other
  in
  let only_alone option =
    if there option && in_a_set ask then Refused.refuse 72 "Running the validate command with { %s: true } can only be performed in standalone mode." option
  in
  if there "metadata" && List.exists there [ "full"; "background"; "checkBSONConformance"; "enforceFastCount"; "repair"; "fixMultikey" ] then
    Refused.refuse 72 "Running the validate command with { metadata: true } is not supported with any other options";
  List.iter refuse_together [ ("checkBSONConformance", "repair"); ("background", "full"); ("background", "repair") ];
  List.iter only_alone [ "repair"; "fixMultikey" ];
  if there "background" && not (in_a_set ask) then
    Refused.refuse 115 "Running the validate command with { background: true } is not supported in standalone mode"

let mode (ask : Ask.t) = if Fields.flag ask.cmd "repair" then Repair else if Fields.flag ask.cmd "fixMultikey" then Adjust else Look
let repairs ask = mode ask <> Look
let shown_mode = function Look -> "None" | Repair -> "FixErrors" | Adjust -> "AdjustMultikey"

(* ---- what was found ------------------------------------------------------------------------------------------- *)

let sound spec entries : Check.index = { spec; entries; multikey = false; wrong = [] }
let nothing_read : Check.t = { documents = 0; unreadable = 0; invalid = 0; wrong = []; indexes = [] }

(* MongoDB counts the index of the [_id] with the others, and here the documents lie by it *)
let with_id c (found : Check.t) =
  match Engine.kind c with
  | Ordinary -> { found with indexes = sound Key.id found.documents :: found.indexes }
  | Capped _ | Clustered _ | Series _ | View _ -> found

let in_words (found : Check.t) =
  found.wrong @ List.concat_map (fun (i : Check.index) -> List.map (fun wrong -> i.spec.name ^ ": " ^ wrong) i.wrong) found.indexes

let of_index (i : Check.index) =
  let errors = if i.wrong = [] then [] else [ ("errors", Bson.array (List.map Bson.str i.wrong)) ] in
  (i.spec.name, Bson.doc ([ ("valid", Bson.Bool (i.wrong = [])); ("spec", Document (Key.description i.spec)); ("isMultikey", Bool i.multikey) ] @ errors))

let told ask name ?uuid ?(repaired = false) (found : Check.t) : (string * Bson.t) list =
  let warnings = if found.invalid > 0 then [ Bson.str "Detected one or more documents not compliant with the collection's schema." ] else [] in
  let counts = [ ("nInvalidDocuments", Bson.Int found.unreadable); ("nNonCompliantDocuments", Int found.invalid); ("nrecords", Int found.documents) ] in
  [ ("valid", Bson.Bool (Check.is_sound found)); ("repaired", Bool repaired); ("repairMode", String (shown_mode (mode ask))); ("ns", String (Ask.namespace ask name)) ]
  @ Option.fold ~none:[] ~some:(fun data -> [ ("uuid", Bson.Binary { subtype = 4; data }) ]) uuid
  @ [ ("warnings", Bson.Array warnings); ("errors", Array (List.map Bson.str (in_words found))) ]
  @ (if Fields.flag ask.cmd "metadata" then [] else counts)
  @ [ ("nIndexes", Int (List.length found.indexes)); ("keysPerIndex", Document (List.map (fun (i : Check.index) -> (i.spec.name, Bson.Int i.entries)) found.indexes));
      ("indexDetails", Document (List.map of_index found.indexes)) ]

(* an index cannot be built from documents that cannot be read *)
let repair (ask : Ask.t) e c (found : Check.t) =
  let is_wrong (spec : Key.spec) = List.exists (fun (i : Check.index) -> i.spec.name = spec.name && i.wrong <> []) found.indexes in
  if mode ask = Look || found.unreadable > 0 || List.for_all (fun (i : Check.index) -> i.wrong = []) found.indexes then None
  else begin
    Engine.rebuild_indexes e ~pace:(Ask.pace ask) c is_wrong;
    Some (Engine.check e ~pace:(Ask.pace ask) c)
  end

let validated ask e c =
  Ask.no_view ask c;
  let told = told ask (Engine.name c) ~uuid:(Engine.uuid c) in
  if Fields.flag ask.cmd "metadata" then told (with_id c { nothing_read with indexes = List.map (fun spec -> sound spec 0) (Engine.indexes c) })
  else
    let found = Engine.check e ~pace:(Ask.pace ask) c in
    let after = repair ask e c found in
    told ~repaired:(after <> None) (with_id c (Option.value ~default:found after))

let validate (ask : Ask.t) =
  check_options ask;
  let name = Ask.collection ask in
  let derived documents =
    let n = Seq.length documents in
    told ask name { nothing_read with documents = n; indexes = (if Ask.is_log ask name then [] else [ sound Key.id n ]) }
  in
  match Ask.existing ask name with
  | Some (e, c) -> Answer.values (validated ask e c)
  | None -> (
    match Derived.documents ask name [] with
    | Some documents -> Answer.values (derived documents)
    | None -> Refused.refuse 26 "Collection '%s' does not exist to validate." (Ask.namespace ask name))

(* ---- what is done for it --------------------------------------------------------------------------------------- *)

let there (ask : Ask.t) ~view =
  match Ask.existing ask (Ask.collection ask) with
  | Some (_, c) when Engine.is_view c -> Refused.refuse 166 "%s" view
  | Some found -> found
  | None -> Refused.refuse 26 "collection does not exist"

let reindex (ask : Ask.t) =
  if in_a_set ask then
    Refused.refuse 20 "reIndex is only allowed on a standalone mongod instance. Cannot reIndex '%s' while replication is active" (Ask.namespace ask (Ask.collection ask));
  let e, c = there ask ~view:"can't re-index a view" in
  let n = Bson.Int (Indexes.number c) in
  Engine.rebuild_indexes e ~pace:(Ask.pace ask) c (fun _ -> true);
  Answer.values [ ("nIndexesWas", n); ("nIndexes", n); ("indexes", Array (Indexes.described c)) ]

let compact_fields = Fields.[ ("force", Flag); ("freeSpaceTargetMB", Number); ("dryRun", Flag) ]

(* The file has no holes to close. *)
let compact (ask : Ask.t) =
  let name = Ask.collection ask in
  (match Fields.number ask.cmd "freeSpaceTargetMB" with
   | Some n when n < 1 -> Refused.refuse 2 "BSON field 'freeSpaceTargetMB' value must be >= 1, actual value '%d'" n
   | _ -> ());
  if in_a_set ask && not (Fields.flag ask.cmd "force") then
    Refused.refuse 20 "will not run compact on an active replica set primary as this will slow down other running operations. use force:true to force";
  if Derived.sizes ask name = None then ignore (there ask ~view:"can't compact a view");
  Answer.values [ ((if Fields.flag ask.cmd "dryRun" then "estimatedBytesFreed" else "bytesFreed"), Int 0) ]

let plan_fields = Fields.[ ("query", Object); ("projection", Object); ("sort", Object) ]
let forget_plans ask = Option.iter (fun (_, c) -> Ask.no_view ask c) (Ask.existing ask (Ask.collection ask)); []

(* ---- the disk ------------------------------------------------------------------------------------------------- *)

let sync_fields = Fields.[ ("lock", Truth); ("fsyncLockAcquisitionTimeoutMillis", Count) ]
let locks (ask : Ask.t) = ("lockCount", Bson.Int64 (Int64.of_int (Frozen.count ask.server.frozen)))

let sync (ask : Ask.t) =
  let server = ask.server and locks_it = Fields.flag ask.cmd "lock" in
  if locks_it then Frozen.lock server.frozen (List.map snd (Databases.all server.databases));
  List.iter (fun (_, engine) -> Engine.sync engine) (Databases.opened server.databases);
  if not locks_it then Answer.values [ ("numFiles", Int 1) ]
  else
    Answer.values
      [ ("info", String "now locked against writes, use db.fsyncUnlock() to unlock"); locks ask; ("seeAlso", String "http://dochub.mongodb.org/core/fsynccommand") ]

let unlock (ask : Ask.t) =
  if not (Frozen.unlock ask.server.frozen) then Refused.refuse 20 "fsyncUnlock called when not locked";
  Answer.values [ ("info", String "fsyncUnlock completed"); locks ask ]
