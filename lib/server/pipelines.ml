open Burrow
open Query

let fields =
  Reading.shared
  @ Fields.[ ("pipeline", Any); ("cursor", Any); ("explain", Any); ("allowDiskUse", Not_null Flag); ("bypassDocumentValidation", Truth); ("let", Object);
             ("needsMerge", Flag); ("fromRouter", Flag); ("fromMongos", Flag); ("isMapReduceCommand", Flag); ("exchange", Object);
             ("requestReshardingResumeToken", Flag); Meant.field ]

(* ---- the stages --------------------------------------------------------------------------------------- *)

let cursor_fields = Fields.make [ ("batchSize", Count) ]

let stages (ask : Ask.t) =
  match Bson.get ask.cmd "pipeline" with
  | Some (Array stages) ->
    let is_stage = function Bson.Document _ -> () | _ -> Refused.refuse 14 "Each element of the 'pipeline' array must be an object" in
    List.iter is_stage stages;
    stages
  | Some _ -> Refused.refuse 14 "A pipeline must be an array of objects"
  | None -> Fields.missing ask.name "pipeline"

let name_of = function Bson.Document [ (name, _) ] -> name | _ -> Refused.refuse 40323 "A pipeline stage specification object must contain exactly one field."

let out_fields = Fields.(make ~others:true [ ("timeseries", Part Creating.series_fields) ])

(* the database that this stage writes to, if it names one *)
let named : Bson.t -> string option = function
  | Document [ ("$out", (Document _ as into)) ] -> Fields.check_all out_fields "$out" into; Bson.get_string into "db"
  | Document [ ("$merge", spec) ] -> Option.bind (Bson.get spec "into") (fun into -> Bson.get_string into "db")
  | _ -> None

(* where the last stage writes to *)
let target (ask : Ask.t) = { ask with db = Option.value ~default:ask.db (List.find_map named (stages ask)) }

(* a stream of what happens in all databases is about all of them *)
let databases (ask : Ask.t) =
  match stages ask with
  | Document [ ("$changeStream", spec) ] :: _ when Bson.get spec "allChangesForCluster" = Some (Bool true) -> [ "*" ]
  | _ -> List.sort_uniq String.compare [ ask.db; (target ask).db ]

let output stages = match List.rev stages with Bson.Document [ ((("$out" | "$merge"), _) as last) ] :: _ -> Some last | _ -> None
let output_of stages = Option.map fst (output stages)
let writes ask = output_of (stages ask) <> None

(* the levels that stages go with *)
let check_concern (ask : Ask.t) stages =
  let refuse level fmt = Printf.ksprintf (Concerns.unsupported "aggregate" level) fmt in
  let only wanted name level =
    if level <> wanted then refuse level "Aggregation stage %s cannot run with a readConcern other than '%s'. Current readConcern: %s" name wanted level
  in
  let check level = function
    | "$changeStream" as name -> only "majority" name level
    | ("$currentOp" | "$listLocalSessions" | "$planCacheStats" | "$listSearchIndexes") as name -> only "local" name level
    | ("$out" | "$merge") as name when level = "linearizable" -> refuse level "%s cannot be used with a 'linearizable' read concern level" name
    | _ -> ()
  in
  Option.iter (fun level -> List.iter (fun stage -> check level (name_of stage)) stages) (Fields.text (Fields.object_ ask.cmd "readConcern") "level")

let explains (ask : Ask.t) =
  match Bson.get ask.cmd "explain" with
  | None -> false
  | Some (Bool b) -> b
  | Some _ -> Refused.refuse 14 "explain must be a boolean"

let check_cursor (ask : Ask.t) =
  match Bson.get ask.cmd "cursor" with
  | Some (Document _ as d) -> Fields.check_all cursor_fields "cursor" d
  | Some _ -> Refused.refuse 14 "cursor field must be missing or an object"
  | None -> if not (explains ask) then Refused.refuse 9 "The 'cursor' option is required, except for aggregate with the explain argument"

(* ---- writing what comes out ------------------------------------------------------------------------------- *)

let written ask ~ns into f =
  Option.iter (fun stage -> Written.by (target ask) ~ns stage into f) (output (stages ask));
  Batches.made ask ~ns []

let internal (ask : Ask.t) name =
  let db = (target ask).db in
  if List.mem db [ "admin"; "config"; "local" ] then
    if name = "$out" then Refused.refuse 31321 "Can't $out to internal database: %s" db else Refused.refuse 31320 "Cannot $merge to internal database: %s" db

let not_raw (ask : Ask.t) stages =
  match output stages with
  | Some ("$out", into) when Fields.flag ask.cmd "rawData" ->
    let name = match into with String name -> name | into -> Option.value ~default:"" (Bson.get_string into "coll") in
    Refused.refuse 10203900 "Can't $out to collection: %s with rawData enabled" name
  | _ -> ()

let last_apart stages = match List.rev stages with [] -> ([], []) | last :: before -> (List.rev before, [ last ])

(* what the stages before the last one gave *)
let written_over ask ~ns ~vars output docs last =
  written ask ~ns output (fun e tx -> Engine.aggregate_over e ~tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ~vars docs last)

(* over documents that are of no collection *)
let over (ask : Ask.t) ?behind ~ns ~vars docs stages =
  let read stages =
    match Ask.engine_opt ask with
    | Some e -> Engine.aggregate_over e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ~vars ?behind docs stages
    | None -> Aggregate.run ~host:(Ask.host ask) (Aggregate.compile ~vars ?behind stages) docs
  in
  let before, last = last_apart stages in
  match if output stages = None then None else Aggregate.output (Aggregate.compile ~vars last) with
  | None ->
    let understood () = ignore (Aggregate.compile ~vars ?behind stages) in
    Batches.made ask ~ns (Batches.during (Batches.pipeline ask ns) ~understood (fun () -> read stages))
  | Some output -> written_over ask ~ns ~vars output (List.to_seq (read before)) last

(* ---- in a transaction --------------------------------------------------------------------------------------- *)

let refuse_in_transaction stages =
  let refuse = function
    | ("$out" | "$merge") as name -> Refused.refuse 263 "%s cannot be used in a transaction" name
    | ("$collStats" | "$indexStats" | "$planCacheStats") as name -> Refused.refuse 263 "Stage not supported inside of a multi-document transaction: %s" name
    | ("$changeStream" | "$currentOp" | "$listLocalSessions" | "$listSessions") as name ->
      Refused.refuse 263 "Operation not permitted in transaction :: caused by :: Aggregation stage %s cannot run within a multi-document transaction." name
    | _ -> ()
  in
  List.iter (fun stage -> refuse (name_of stage)) stages

(* ---- over a collection ---------------------------------------------------------------------------------------- *)

let need_collection ~vars : Bson.t list -> 'a = function
  | [] -> Refused.refuse 73 "{aggregate: 1} is not valid for an empty pipeline."
  | stage :: _ as stages ->
    let refuse () = Refused.refuse 73 "{aggregate: 1} is not valid for '%s'; a collection is required." (Change_stages.first_of stage) in
    (match Aggregate.compile ~vars stages with _ -> () | exception Refused.Refused (73, _) -> ());
    refuse ()

(* What a stream is asked for, and what is to be done with its events. The collation of the collection is none for what happens in it. *)
let stream (ask : Ask.t) only spec rest =
  let asked = Change_options.read ~db:ask.db ~collection:only spec in
  let check_kind (_, c) =
    match Engine.kind c with
    | View _ | Series _ -> Refused.refuse 166 "Namespace %s is a view, not a collection" (Ask.namespace ask (Engine.name c))
    | Ordinary | Capped _ | Clustered _ -> ()
  in
  Option.iter check_kind (Option.bind only (Ask.existing ask));
  (asked, Change_stages.compile ~vars:(Ask.vars ask ask.cmd) rest)

let of_collection ask (e, c) ~vars ~ns ~docs stages =
  let hint = Bson.get ask.Ask.cmd "hint" in
  Hint.check hint;
  let source stages = Staged.make ask (e, c) ~vars ?hint stages in
  let whole = source stages in
  match Aggregate.output (Staged.compile ask whole) with
  | None -> Batches.first ask ~ns ~docs (Staged.cursor ask e whole)
  | Some output when ask.snapshot = None && (target ask).db = ask.db && not (Staged.is_apart whole) ->
    written ask ~ns output (fun _ tx ->
        let c, stages = Staged.for_engine whole in
        Engine.aggregate e ~tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint:whole.hint ~vars ?sort:whole.sort c stages)
  | Some output -> let before, last = last_apart stages in written_over ask ~ns ~vars output (Staged.read ask e (source before)) last

let into (ask : Ask.t) ~vars found stages =
  let ns = Ask.namespace ask (Ask.collection_name ask (Bson.get ask.cmd "aggregate")) in
  Option.iter (internal ask) (output_of stages);
  match found with
  | Some there -> ignore (of_collection ask there ~vars ~ns ~docs:0 stages)
  | None -> ignore (over ask ~ns ~vars Seq.empty stages)

let run (ask : Ask.t) only stages =
  let ns = Ask.namespace ask (Option.value ~default:"$cmd.aggregate" only) in
  let docs = Batches.of_cursor_option ask in
  match (stages, only) with
  | Bson.Document [ ("$changeStream", spec) ] :: rest, _ ->
    let asked, stages = stream ask only spec rest in
    Batches.first ask ~ns ~docs (Changes (Changes.open_ ask.server.databases ask.server.listeners asked stages))
  | _ -> (
    let found = Option.bind only (Ask.existing ask) in
    let vars = Ask.vars ask ?of_:found ask.cmd in
    match (Sources.of_ ask ~vars only stages, only, found) with
    | Some (docs, rest), _, _ -> over ask ~behind:true ~ns ~vars docs rest
    | None, None, _ -> need_collection ~vars stages
    | None, _, Some there -> of_collection ask there ~vars ~ns ~docs stages
    | None, Some name, None ->
      let pipeline = Aggregate.compile ~vars stages in
      if Aggregate.is_near pipeline then Nearby.no_collection ns;
      Reading.no_texts ask name (fst (Aggregate.split pipeline)).selector;
      over ask ~ns ~vars (Derived.documents ask name stages) stages)

let check_meant (ask : Ask.t) only stages =
  let refuse_with code what = if Fields.there ask.cmd Meant.name then Refused.refuse code "collectionUUID is not supported for a %s" what in
  match (stages, only) with
  | Bson.Document [ ("$changeStream", _) ] :: _, _ -> refuse_with 4928900 "change stream"
  | _, None -> refuse_with 4928901 "collectionless aggregation"
  | _, Some name -> Meant.check ask name ask.cmd

let aggregate ~explain (ask : Ask.t) =
  let only =
    match Bson.get ask.cmd ask.name with
    | Some v when Bson.as_float v = Some 1. -> None
    | Some v when Fields.whole v <> None -> Refused.refuse 2 "Invalid command format: the 'aggregate' field must specify a collection name or 1"
    | v -> Some (Ask.collection_name ask v)
  in
  let stages = stages ask in
  Option.iter (internal ask) (output_of stages);
  not_raw ask stages;
  check_cursor ask;
  check_concern ask stages;
  if ask.transaction <> None then refuse_in_transaction stages;
  check_meant ask only stages;
  if explains ask then explain ask else run ask only stages
