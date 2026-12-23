open Burrow
open Query

(* ---- whether all is as it should be -------------------------------------------------------------------------- *)

let refuse_together one other = Refused.refuse 72 "Running the validate command with both { %s: true } and { %s: true } is not supported." one other

let check_options (ask : Ask.t) =
  let there = Fields.flag ask.cmd in
  let only_alone option =
    if there option then
      if ask.server.replica_set = None then Ask.refuse_option option
      else Refused.refuse 72 "Running the validate command with { %s: true } can only be performed in standalone mode." option
  in
  List.iter (fun (one, other) -> if there one && there other then refuse_together one other) [ ("checkBSONConformance", "repair"); ("background", "full") ];
  List.iter only_alone [ "repair"; "fixMultikey" ];
  if there "metadata" && List.exists there [ "full"; "background"; "checkBSONConformance"; "enforceFastCount" ] then
    Refused.refuse 72 "Running the validate command with { metadata: true } is not supported with any other options"

(* MongoDB counts the index of the [_id] with the others, and here the documents lie by it *)
let of_indexes c (found : Check.t) =
  let one (i : Check.index) : string * int * Bson.t =
    let errors = if i.wrong = [] then [] else [ ("errors", Bson.array (List.map Bson.str i.wrong)) ] in
    (i.spec.name, i.entries, Bson.doc ([ ("valid", Bson.Bool (i.wrong = [])); ("spec", Document (Key.description i.spec)); ("isMultikey", Bool i.multikey) ] @ errors))
  in
  let known = List.map one found.indexes in
  match Engine.kind c with
  | Ordinary -> one { spec = Key.id; entries = found.documents; multikey = false; wrong = [] } :: known
  | Capped _ | Clustered _ | Series _ | View _ -> known

let of_documents c (found : Check.t) =
  let warnings = if found.invalid > 0 then [ Bson.str "Detected one or more documents not compliant with the collection's schema." ] else [] in
  let in_words = found.wrong @ List.concat_map (fun (i : Check.index) -> List.map (fun wrong -> i.spec.name ^ ": " ^ wrong) i.wrong) found.indexes in
  let indexes = of_indexes c found in
  [ ("valid", Bson.Bool (Check.is_sound found)); ("warnings", Array warnings); ("errors", Array (List.map Bson.str in_words));
    ("nInvalidDocuments", Int found.unreadable); ("nNonCompliantDocuments", Int found.invalid); ("nrecords", Int found.documents);
    ("keysPerIndex", Document (List.map (fun (name, entries, _) -> (name, Bson.Int entries)) indexes));
    ("indexDetails", Document (List.map (fun (name, _, details) -> (name, details)) indexes)) ]

let validate (ask : Ask.t) =
  check_options ask;
  let name = Ask.collection ask in
  match Ask.existing ask name with
  | None -> Refused.refuse 26 "Collection '%s' does not exist to validate." (Ask.namespace ask name)
  | Some (e, c) ->
    Ask.no_view ask c;
    let found =
      if Fields.flag ask.cmd "metadata" then [ ("valid", Bson.Bool true); ("warnings", Array []); ("errors", Array []) ]
      else of_documents c (Engine.check e ~pace:(Ask.pace ask) c)
    in
    Answer.values
      ([ ("ns", Bson.str (Ask.namespace ask name)); ("uuid", Bson.Binary { subtype = 4; data = Engine.uuid c }); ("repaired", Bool false);
         ("nIndexes", Int (Indexes.number c)) ]
      @ found)

(* ---- room --------------------------------------------------------------------------------------------------- *)

(* The file has no holes to close: what is freed is written to again. *)
let compact_fields = Fields.[ ("force", Flag); ("freeSpaceTargetMB", Number); ("dryRun", Flag) ]
let compact ask = ignore (Ask.there ask (Ask.collection ask)); Answer.values [ ("bytesFreed", Int64 0L) ]

let sync_fields = Fields.[ ("lock", Truth); ("async", Truth) ]

let sync (ask : Ask.t) =
  if Fields.flag ask.cmd "lock" then Ask.refuse_option "lock";
  List.iter (fun (_, engine) -> Engine.sync engine) (Databases.opened ask.server.databases);
  Answer.values [ ("numFiles", Int 1) ]

let plan_fields = Fields.[ ("query", Object); ("projection", Object); ("sort", Object) ]
