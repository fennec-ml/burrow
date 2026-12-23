open Burrow
open Query

let fields =
  Reading.shared
  @ Fields.[ ("pipeline", Any); ("cursor", Any); ("explain", Any); ("allowDiskUse", Not_null Flag); ("bypassDocumentValidation", Truth); ("let", Object);
             ("needsMerge", Flag); ("fromRouter", Flag); ("fromMongos", Flag); ("isMapReduceCommand", Flag); ("exchange", Object);
             ("requestReshardingResumeToken", Flag); Meant.field ]

(* ---- the stages --------------------------------------------------------------------------------------- *)

let cursor_fields = Fields.make [ ("batchSize", Count) ]

let given (ask : Ask.t) =
  match Bson.get ask.cmd "pipeline" with
  | Some (Array stages) ->
    let is_stage = function Bson.Document _ -> () | _ -> Refused.refuse 14 "Each element of the 'pipeline' array must be an object" in
    List.iter is_stage stages;
    stages
  | Some _ -> Refused.refuse 14 "A pipeline must be an array of objects"
  | None -> Fields.missing ask.name "pipeline"

let name_of = function Bson.Document [ (name, _) ] -> name | _ -> Refused.refuse 40323 "A pipeline stage specification object must contain exactly one field."

let out_fields = Fields.(make ~others:true [ ("timeseries", Part Creating.series_fields) ])

(* [$out] and [$merge] can name a database, but an engine knows only itself: so which one that is, and the stage without it. What [$out]
   says of a time series is about the collection, and nothing that is written. *)
let apart (stage : Bson.t) =
  let place : Bson.t -> string option * Bson.t = function
    | Document ([ ("db", String db); ("coll", into) ] | [ ("coll", into); ("db", String db) ]) -> (Some db, into)
    | into -> (None, into)
  in
  match stage with
  | Document [ ("$out", (Document fields as spec)) ] ->
    Fields.check_all out_fields "$out" spec;
    let db, into = place (Document (List.remove_assoc "timeseries" fields)) in
    (db, Bson.Document [ ("$out", into) ])
  | Document [ ("$merge", Document fields) ] ->
    let db, into = place (Option.value ~default:Bson.Null (List.assoc_opt "into" fields)) in
    (db, if db = None then stage else Document [ ("$merge", Document (List.map (fun (name, v) -> (name, if name = "into" then into else v)) fields)) ])
  | stage -> (None, stage)

let stages ask = List.map (fun stage -> snd (apart stage)) (given ask)

(* where the last stage writes to *)
let target (ask : Ask.t) = { ask with db = Option.value ~default:ask.db (List.find_map (fun stage -> fst (apart stage)) (given ask)) }

(* a stream of what happens in all databases is about all of them *)
let databases (ask : Ask.t) =
  match given ask with
  | Document [ ("$changeStream", spec) ] :: _ when Bson.get spec "allChangesForCluster" = Some (Bool true) -> [ "*" ]
  | _ -> List.sort_uniq String.compare [ ask.db; (target ask).db ]

let series_of stages = match List.rev stages with Bson.Document [ ("$out", spec) ] :: _ -> Fields.object_opt spec "timeseries" | _ -> None
let output_of stages = match List.rev stages with Bson.Document [ ((("$out" | "$merge") as name), _) ] :: _ -> Some name | _ -> None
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

(* That of [$out] with [timeseries] is made as one, or is such a one already. *)
let need_series (ask : Ask.t) tx name how =
  let e = Ask.engine ask and wanted = Creating.series ask name (Document []) how in
  match (Option.map Engine.kind (Engine.collection_opt e ~tx name), wanted) with
  | None, _ -> Engine.create_collection e ~tx (Engine.collection e name) ~kind:wanted ()
  | Some (Series was), Series s when s.time = was.time && s.meta = was.meta && s.span = was.span -> ()
  | Some (Series _ as was), _ ->
    Refused.refuse 7406103 "Time-series options inputted must match the existing time-series collection. Received: %s Found: %s" (Shown.value how)
      (Shown.value (Document (Kind.options was)))
  | Some _, _ -> Refused.refuse 7268700 "Cannot create a time-series collection from a non time-series collection or view."

(* [$merge] needs a unique index *)
let check_merged ask c =
  match Engine.kind c with
  | Series _ -> Refused.refuse 1074330 "Cannot find index to verify that join fields will be unique: Timeseries collections cannot have unique indexes"
  | Ordinary | View _ | Capped _ | Clustered _ -> Ask.no_view ask c

let check_replaced ask c =
  match Engine.kind c with
  | Capped _ -> Refused.refuse 17152 "namespace '%s' is capped so it can't be used for $out" (Ask.namespace ask (Engine.name c))
  | Ordinary | View _ | Clustered _ | Series _ -> ()

let written ask ~ns (output : Output.t) f =
  let there = target ask and stage = output_of (stages ask) in
  let is_there = Option.map snd (Ask.existing there output.into) in
  if stage = Some "$merge" then Option.iter (check_merged there) is_there;
  let write () =
    if stage = Some "$out" then Option.iter (check_replaced there) is_there;
    Writing.as_one there (Writing.into there output.into) (fun tx ->
        Option.iter (need_series there tx output.into) (series_of (given ask));
        ignore (f (Ask.engine there) tx))
  in
  Batches.during ("aggregate command on namespace: " ^ ns) write;
  Batches.made ask ~ns []

let internal (ask : Ask.t) name =
  let db = (target ask).db in
  if List.mem db [ "admin"; "config"; "local" ] then
    if name = "$out" then Refused.refuse 31321 "Can't $out to internal database: %s" db else Refused.refuse 31320 "Cannot $merge to internal database: %s" db

(* The last stage writes what [read] gives for the others. *)
let read_first ask ~ns ?vars stages read =
  let last, before = match List.rev stages with [] -> ([], []) | last :: before -> ([ last ], List.rev before) in
  match Aggregate.output (Aggregate.compile ?vars last) with
  | None ->
    let understood () = ignore (Aggregate.compile ?vars stages) in
    Batches.made ask ~ns (Batches.during ("aggregate command on namespace: " ^ ns) ~understood (fun () -> read stages))
  | Some output ->
    let docs = List.to_seq (read before) in
    written ask ~ns output (fun e tx -> Engine.aggregate_over e ~tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?vars docs last)

(* over documents that are of no collection *)
let over (ask : Ask.t) ~ns ?vars docs stages =
  let pace = Ask.pace ask in
  read_first ask ~ns ?vars stages (fun stages ->
      match Ask.engine_opt ask with
      | Some e -> Engine.aggregate_over e ?tx:(Ask.tx ask) ~pace ~effort:(Ask.effort ask) ?vars docs stages
      | None -> Aggregate.run ~pace (Aggregate.compile ?vars stages) docs)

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

let need_collection : Bson.t list -> 'a = function
  | [] -> Refused.refuse 73 "{aggregate: 1} is not valid for an empty pipeline."
  | stage :: _ -> Refused.refuse 73 "{aggregate: 1} is not valid for '%s'; a collection is required." (name_of stage)

(* what a stream is asked for, and what is to be done with its events *)
let stream (ask : Ask.t) only ?vars spec rest =
  let asked = Change_options.read ~db:ask.db ~collection:only spec in
  let check_kind (_, c) =
    match Engine.kind c with
    | View _ | Series _ -> Refused.refuse 166 "Namespace %s is a view, not a collection" (Ask.namespace ask (Engine.name c))
    | Ordinary | Capped _ | Clustered _ -> ()
  in
  Option.iter check_kind (Option.bind only (Ask.existing ask));
  (asked, Change_stages.compile ?vars rest)

let of_collection ask (e, c) ?vars ~ns ~docs stages =
  let hint = Bson.get ask.Ask.cmd "hint" in
  Hint.check hint;
  let source = Staged.make ask (e, c) ?hint stages in
  match Aggregate.output (Staged.compile ask ?vars source) with
  | None -> Batches.first ask ~ns ~docs (Staged.cursor ask e ?vars source)
  | Some output ->
    let read tx = Engine.aggregate e ?tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) ?hint:source.hint ?vars ?sort:source.sort source.base in
    if ask.snapshot = None && (target ask).db = ask.db then written ask ~ns output (fun _ tx -> read (Some tx) source.stages)
    else read_first ask ~ns ?vars source.stages (read (Ask.tx ask))

let run (ask : Ask.t) only stages =
  let ns = Ask.namespace ask (Option.value ~default:"$cmd.aggregate" only) in
  let vars = Ask.vars ask ask.cmd in
  let docs = Batches.of_cursor_option ask in
  match (stages, only) with
  | Bson.Document [ ("$changeStream", spec) ] :: rest, _ ->
    let asked, stages = stream ask only ?vars spec rest in
    Batches.first ask ~ns ~docs (Changes (Changes.open_ ask.server.databases asked stages))
  | _ -> (
    match (Sources.of_ ask ?vars only stages, only) with
    | Some (docs, rest), _ -> over ask ~ns ?vars docs rest
    | None, None -> need_collection stages
    | None, Some name -> (
      match Ask.existing ask name with
      | Some there -> of_collection ask there ?vars ~ns ~docs stages
      | None ->
        if Aggregate.is_near (Aggregate.compile ?vars stages) then Nearby.no_collection ns;
        over ask ~ns ?vars (List.to_seq (Option.value ~default:[] (Derived.documents ask name))) stages))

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
  check_cursor ask;
  check_concern ask stages;
  Ask.collation ask.cmd;
  if ask.place <> None then refuse_in_transaction stages;
  check_meant ask only stages;
  if explains ask then explain ask else run ask only stages
