open Burrow
open Query

let fields =
  Reading.shared
  @ Fields.[ ("pipeline", Any); ("cursor", Any); ("explain", Any); ("allowDiskUse", Not_null Flag); ("bypassDocumentValidation", Truth); ("let", Object);
             ("needsMerge", Flag); ("fromRouter", Flag); ("fromMongos", Flag); ("isMapReduceCommand", Flag); ("exchange", Object);
             ("requestReshardingResumeToken", Flag); ("collectionUUID", Any) ]

(* ---- the stages --------------------------------------------------------------------------------------- *)

let cursor_fields = Fields.make [ ("batchSize", Count) ]

(* a pipeline can name the database that it is in *)
let within (ask : Ask.t) (stages : Bson.t list) =
  let place = function Bson.Document [ ("db", Bson.String db); ("coll", coll) ] when db = ask.db -> coll | into -> into in
  let stage = function
    | Bson.Document [ ("$out", v) ] -> Bson.Document [ ("$out", place v) ]
    | Document [ ("$merge", Document fields) ] ->
      Document [ ("$merge", Document (List.map (fun (k, v) -> (k, if k = "into" then place v else v)) fields)) ]
    | stage -> stage
  in
  List.map stage stages

let stages (ask : Ask.t) =
  match Bson.get ask.cmd "pipeline" with
  | Some (Array stages) ->
    let is_stage = function Bson.Document _ -> () | _ -> Refused.refuse 14 "Each element of the 'pipeline' array must be an object" in
    List.iter is_stage stages;
    within ask stages
  | Some _ -> Refused.refuse 14 "A pipeline must be an array of objects"
  | None -> Fields.missing ask.name "pipeline"

let name_of = function Bson.Document [ (name, _) ] -> name | _ -> Refused.refuse 40323 "A pipeline stage specification object must contain exactly one field."

(* a stream of what happens in all databases is about all of them *)
let databases (ask : Ask.t) =
  match Bson.get ask.cmd "pipeline" with
  | Some (Array (Document [ ("$changeStream", spec) ] :: _)) when Bson.get spec "allChangesForCluster" = Some (Bool true) -> [ "*" ]
  | _ -> [ ask.db ]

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
    | ("$currentOp" | "$listLocalSessions" | "$planCacheStats") as name -> only "local" name level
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

let written ask ~ns (output : Output.t) f =
  let e = Ask.engine ask in
  Writing.as_one ask (Writing.into ask output.into) (fun tx -> ignore (f e tx));
  Batches.all ask ~ns []

(* over documents that are of no collection *)
let over (ask : Ask.t) ~ns ?vars docs stages =
  let pipeline = Aggregate.compile ?vars stages and pace = Ask.pace ask in
  match (Aggregate.output pipeline, Ask.engine_opt ask) with
  | Some output, _ -> written ask ~ns output (fun e tx -> Engine.aggregate_over e ~tx ~pace ?vars docs stages)
  | None, Some e -> Batches.all ask ~ns (Engine.aggregate_over e ?tx:(Ask.tx ask) ~pace ?vars docs stages)
  | None, None -> Batches.all ask ~ns (Aggregate.run ~pace pipeline docs)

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

let only_needed rest : Bson.t =
  let shown name shown = (name, Bson.Int (if shown then 1 else 0)) in
  match Aggregate.fields rest with
  | None -> Document []
  | Some names -> Document (shown "_id" (List.mem "_id" names) :: List.map (fun name -> shown name true) (List.filter (( <> ) "_id") names))

let of_collection ask (e, c) ?vars pipeline stages : Cursors.source =
  let first, rest = Aggregate.split pipeline in
  if Aggregate.goes_one_by_one rest then begin
    let from = Engine.cursor e ?vars ~sort:first.sort ~skip:first.skip ?limit:first.limit ~fields:(only_needed rest) c first.selector in
    if Aggregate.is_empty rest then Found from else Piped { from; through = rest; over = [] }
  end
  else Ready { rest = List.map Codec.encode (Engine.aggregate e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ?vars c stages) }

let hinted (ask : Ask.t) c stages =
  let hint = Bson.get ask.cmd "hint" in
  Hint.check hint;
  let tx = Ask.tx ask in
  let selector = Hint.within ?tx c hint (Document []) and order = Hint.order ?tx (Some c) hint (Document []) in
  let first name = function Bson.Document [] -> [] | v -> [ Bson.doc [ (name, v) ] ] in
  first "$match" selector @ first "$sort" order @ stages

let need_collection : Bson.t list -> 'a = function
  | [] -> Refused.refuse 73 "{aggregate: 1} is not valid for an empty pipeline."
  | stage :: _ -> Refused.refuse 73 "{aggregate: 1} is not valid for '%s'; a collection is required." (name_of stage)

let watch (ask : Ask.t) only ?vars spec rest =
  (match spec with
   | Bson.Document _ -> ()
   | v -> Refused.refuse 6188500 "$changeStream must take a nested object but found: $changeStream: %s" (Shown.value v));
  Changes.open_ ask.server.databases (Changes.scope ~db:ask.db ~collection:only spec) ?vars spec rest

let is_stream = function Bson.Document [ ("$changeStream", _) ] -> true | _ -> false

let run (ask : Ask.t) only stages =
  if List.exists is_stream (List.drop 1 stages) then Refused.refuse 40602 "$changeStream is only valid as the first stage in a pipeline";
  let ns = Ask.namespace ask (Option.value ~default:"$cmd.aggregate" only) in
  let vars = Ask.vars ask ask.cmd in
  let docs = Batches.of_cursor_option ask in
  match (stages, only) with
  | Bson.Document [ ("$changeStream", spec) ] :: rest, _ -> Batches.first ask ~ns ~docs (Changes (watch ask only ?vars spec rest))
  | _ -> (
    match (Sources.of_ ask ?vars only stages, only) with
    | Some (docs, rest), _ -> over ask ~ns ?vars docs rest
    | None, None -> need_collection stages
    | None, Some name -> (
      let found = Ask.existing ask name in
      let indexes = Option.map (fun (_, c) -> Engine.indexes ?tx:(Ask.tx ask) c) found in
      let stages = match found with Some (_, c) -> hinted ask c stages | None -> stages in
      let pipeline = Aggregate.compile ?vars ?indexes stages in
      match (Aggregate.output pipeline, found) with
      | Some _, Some (e, c) when ask.snapshot <> None ->
        let before = List.length stages - 1 in
        let read = Engine.aggregate e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) ?vars c (List.take before stages) in
        over ask ~ns ?vars (List.to_seq read) (List.drop before stages)
      | Some output, _ -> written ask ~ns output (fun e tx -> Engine.aggregate e ~tx ~pace:(Ask.pace ask) ?vars (Engine.collection e name) stages)
      | None, Some (e, c) -> Batches.first ask ~ns ~docs (of_collection ask (e, c) ?vars pipeline stages)
      | None, None -> over ask ~ns ?vars Seq.empty stages))

let aggregate (ask : Ask.t) =
  let only =
    match Bson.get ask.cmd ask.name with
    | Some v when Fields.whole v = Some 1 -> None
    | Some v when Fields.whole v <> None -> Refused.refuse 2 "Invalid command format: the 'aggregate' field must specify a collection name or 1"
    | v -> Some (Ask.collection_name ask v)
  in
  let stages = stages ask in
  check_cursor ask;
  check_concern ask stages;
  Ask.collation ask.cmd;
  if ask.place <> None then refuse_in_transaction stages;
  if explains ask then Explaining.explain ask ask.cmd ~verbosity:"queryPlanner" else run ask only stages
