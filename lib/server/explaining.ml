open Burrow
open Query

let fields = Fields.[ ("explain", Object); ("verbosity", Text) ]

type verbosity = Planner | Stats | All_plans

(* ---- doing it, but for what it would write -------------------------------------------------------------------- *)

(* how many documents come out *)
let found (ask : Ask.t) (asked : Asked.t) e c =
  let { Stages.vars; sort; skip; limit; hint; min; max; _ } = asked.looks_for in
  let tx = Ask.tx ask in
  let cursor = Engine.cursor e ?tx ?hint ?min ?max ~vars ~sort ~skip ?limit ~fields:(Bson.doc [ ("_id", Int 1) ]) c asked.selector in
  Engine.pass ?tx ~pace:(Ask.pace ask) ~effort:(Ask.effort ask) cursor

let came_out (ask : Ask.t) (asked : Asked.t) =
  match (asked.base, asked.staged) with
  | None, _ -> 0
  | Some (e, _), Some staged -> List.length (Staged.all ask e staged)
  | Some (e, c), None -> (
    match ask.name with
    | "count" -> Reading.all_of ask
    | "distinct" -> List.length (Reading.different_values ask)
    | _ -> found ask asked e c)

type ran = { given : int; ms : int; failed : Answer.error option }

let ran ask asked =
  let began = Unix.gettimeofday () in
  let given, failed =
    match came_out ask asked with
    | n -> (n, None)
    | exception e when asked.rest = [] -> ( match Answer.error e with Some e when not (List.mem e.code Writing.of_the_command) -> (0, Some e) | _ -> raise e)
  in
  { given; ms = int_of_float ((Unix.gettimeofday () -. began) *. 1000.); failed }

(* ---- what is told ------------------------------------------------------------------------------------------------- *)

(* whether nothing is done with what is found *)
let is_a_find (asked : Asked.t) = asked.rest = [] && asked.output = None && not asked.near

(* MongoDB says nothing of a query for which it needs no plan *)
let needs_a_plan (ask : Ask.t) (asked : Asked.t) stages =
  (asked.base <> None || List.mem ask.name [ "find"; "aggregate"; "distinct" ])
  && not (List.mem (Stages.name stages) [ "RECORD_STORE_FAST_COUNT"; "EXPRESS_UPDATE"; "EXPRESS_DELETE" ])

let parsed { Stages.selector; vars = { collation; _ }; _ } =
  ("parsedQuery", Parsed.selector ?collation selector) :: Option.fold ~none:[] ~some:(fun c -> [ ("collation", Collation.to_bson c) ]) collation

let planner (ask : Ask.t) (asked : Asked.t) stages =
  let no name = (name, Bson.Bool false) in
  Bson.Document
    (("namespace", Bson.String asked.looks_for.ns)
     :: (if needs_a_plan ask asked stages then parsed asked.looks_for else [])
    @ [ no "indexFilterSet" ]
    @ (if ask.name = "aggregate" && is_a_find asked then [ ("optimizedPipeline", Bson.Bool true) ] else [])
    @ [ no "maxIndexedOrSolutionsReached"; no "maxIndexedAndSolutionsReached"; no "maxScansToExplodeReached"; no "prunedSimilarIndexes";
        ("winningPlan", Stages.planned stages); ("rejectedPlans", Array []) ])

let stats (ask : Ask.t) ran stages ~verbosity =
  let keys, documents = Stages.examined stages (Ask.effort ask) in
  let failure (e : Answer.error) = [ ("errorMessage", Bson.String e.why); ("errorCode", Bson.Int e.code) ] in
  Bson.Document
    ([ ("executionSuccess", Bson.Bool (ran.failed = None)) ]
    @ Option.fold ~none:[] ~some:failure ran.failed
    @ [ ("nReturned", Bson.Int (Stages.given stages)); ("executionTimeMillis", Int ran.ms); ("totalKeysExamined", Int keys); ("totalDocsExamined", Int documents) ]
    @ (if ran.failed = None then [] else [ ("failed", Bson.Bool true) ])
    @ [ ("executionStages", Stages.executed stages) ]
    @ if verbosity = All_plans then [ ("allPlansExecution", Bson.Array []) ] else [])

let as_shown (ask : Ask.t) ({ collation; _ } : Vars.t) : Bson.t -> string * Bson.t = function
  | Document [ ("$match", selector) ] -> ("$match", Parsed.selector ?collation selector)
  | Document [ ("$sort", keys) ] -> ("$sort", Bson.doc [ ("sortKey", keys) ])
  | Document [ ("$unwind", String path) ] -> ("$unwind", Bson.doc [ ("path", String path) ])
  | Document [ ("$out", String name) ] -> ("$out", Bson.doc [ ("coll", String name); ("db", String ask.db) ])
  | Document [ ("$out", into) ] -> ("$out", Bson.doc (List.filter_map (fun name -> Option.map (fun v -> (name, v)) (Bson.get into name)) [ "coll"; "db"; "timeseries" ]))
  | Document [ stage ] -> stage
  | v -> ("", v)

(* Each stage and what it gives, which is what comes to the one behind it: [arrived] at each of them, and [given] by the last. *)
let in_stages ask vars first stages ?output work =
  let all = first :: List.map (as_shown ask vars) stages in
  let told stage n = Bson.Document [ stage; ("nReturned", Int n); ("executionTimeMillisEstimate", Int 0) ] in
  let shown = match work with None -> List.map (fun stage -> Bson.Document [ stage ]) all | Some (arrived, given) -> List.map2 told all (arrived @ [ given ]) in
  let written stage = Bson.Document (as_shown ask vars stage :: if work = None then [] else [ ("nReturned", Bson.Int 0) ]) in
  Bson.Array (shown @ List.map written (Option.to_list output))

let whole (ask : Ask.t) parts =
  let command = Bson.Document (List.filter (fun (name, _) -> name <> "$db") (Bson.fields ask.cmd) @ [ ("$db", String ask.db) ]) in
  Answer.values ((("explainVersion", Bson.str "1") :: parts) @ [ ("command", command); ("serverInfo", Status.about ask) ])

let tell (ask : Ask.t) (asked : Asked.t) ~verbosity =
  let ran = if verbosity = Planner then None else Some (ran ask asked) in
  let looks = Effort.looks (Ask.effort ask) in
  (* if it was done, then in the way in which it was *)
  let plan = match looks with look :: _ -> Some look.plan | [] -> Asked.plan ask asked in
  let asked = Asked.in_full asked plan in
  let stages = Asked.stages asked ?work:(Option.map (fun ran : Stages.work -> { looks; given = ran.given }) ran) plan in
  let found =
    ("queryPlanner", planner ask asked stages)
    :: match ran with Some ran -> [ ("executionStats", stats ask ran stages ~verbosity) ] | None -> []
  in
  if is_a_find asked then whole ask found
  else
    (* a projection that is shown as a part of the find was run as the first stage behind it *)
    let all = List.map snd (Effort.stages (Ask.effort ask)) in
    let before = List.length all - List.length asked.rest in
    let arrived = List.filteri (fun i _ -> i >= before) all in
    let work = Option.map (fun ran -> (arrived, ran.given)) ran in
    let cursor = if asked.near then "$geoNearCursor" else "$cursor" in
    whole ask [ ("stages", in_stages ask asked.looks_for.vars (cursor, Bson.Document found) asked.rest ?output:asked.output work) ]

(* ---- each command ----------------------------------------------------------------------------------------------------- *)

(* a pipeline that reads something else than a collection *)
let of_source (ask : Ask.t) ~vars (docs, rest) ~verbosity =
  let first = as_shown ask vars (List.hd (Fields.list ask.cmd "pipeline")) in
  let output, rest = List.partition Asked.writes rest in
  let counts, pipeline = Aggregate.counted (Aggregate.compile ~vars ~behind:true rest) in
  let work =
    if verbosity = Planner then None
    else
      let given = List.length (Aggregate.run ~host:(Ask.host ask) pipeline docs) in
      Some (List.map (fun (_, n) -> !n) counts, given)
  in
  whole ask [ ("stages", in_stages ask vars first (List.map fst counts) ?output:(List.nth_opt output 0) work) ]

let aggregate (ask : Ask.t) ~verbosity =
  if Fields.there ask.cmd "writeConcern" then Refused.refuse 9 "Aggregation explain does not support the'writeConcern' option";
  let stages = Pipelines.stages ask in
  let only = match Bson.get ask.cmd "aggregate" with Some v when Fields.whole v <> None -> None | v -> Some (Ask.collection_name ask v) in
  match stages with
  | Document [ ("$changeStream", spec) ] :: rest ->
    let _, stages = Pipelines.stream ask only spec rest in
    of_source ask ~vars:(Ask.vars ask ask.cmd) (Seq.empty, Change_stages.of_each_event stages) ~verbosity
  | _ -> (
    let vars = Ask.vars ask ?of_:(Option.bind only (Ask.existing ask)) ask.cmd in
    match Sources.of_ ask ~vars only stages with
    | Some source -> of_source ask ~vars source ~verbosity
    | None -> tell ask (Asked.of_command ask) ~verbosity)

let one_statement ask field =
  match Fields.list ask.Ask.cmd field with
  | [ one ] -> one
  | l ->
    let n = List.length l in
    if n = 0 || n > Status.largest_batch then
      Refused.refuse 16 "Write batch sizes must be between 1 and %d. Got %d operations." Status.largest_batch n;
    Refused.refuse 16 "explained write batches must be of size 1"

let change (ask : Ask.t) =
  match ask.name with
  | "update" ->
    let s = one_statement ask "updates" in
    let asked = Asked.of_statement ask s in
    ignore (Modifier.compile ~vars:asked.looks_for.vars ~filters:(Fields.list s "arrayFilters") (Option.value ~default:Bson.Null (Bson.get s "u")));
    asked
  | "delete" -> Asked.of_statement ask (one_statement ask "deletes")
  | _ -> Writing.check_find_and_modify ask.cmd; Asked.of_command ask

let explained = [ "find"; "count"; "distinct"; "aggregate"; "mapReduce"; "mapreduce"; "update"; "delete"; "findAndModify"; "findandmodify" ]

let explain (ask : Ask.t) ~verbosity =
  let ask = { ask with seen = Seen.start ~stages:true ~each:false () } in
  match ask.name with
  | "aggregate" -> aggregate ask ~verbosity
  | "mapReduce" | "mapreduce" -> aggregate { (Map_reduce.as_aggregate ask) with name = "aggregate" } ~verbosity
  | "update" | "delete" | "findAndModify" | "findandmodify" -> tell ask (change ask) ~verbosity
  | _ -> tell ask (Asked.of_command ask) ~verbosity

let pipeline ask = explain ask ~verbosity:Planner

let check ~fields_of (ask : Ask.t) =
  match fields_of ask.name with
  | None -> Refused.refuse 59 "Explain failed due to unknown command: %s" ask.name
  | Some _ when ask.name = "explain" -> Refused.refuse 20 "Explain cannot explain itself."
  | Some _ when not (List.mem ask.name explained) -> Refused.refuse 20 "Cannot explain cmd: %s" ask.name
  | Some fields ->
    Fields.check fields ask.name ask.cmd;
    Options.check ask.cmd;
    ignore (Options.time_limit ask.cmd);
    Concerns.check_read ask.server ask.cmd ~name:ask.name ~levels:All ~in_transaction:false;
    if ask.name = "aggregate" then
      if Fields.there ask.cmd "explain" then Refused.refuse 9 "The 'explain' option is illegal when a explain verbosity is also provided"
      else if not (Fields.there ask.cmd "cursor") then Refused.refuse 9 "The 'cursor' option is required, except for aggregate with the explain argument"

let run ~fields_of (ask : Ask.t) =
  let verbosity =
    match Fields.text ask.cmd "verbosity" with
    | Some "queryPlanner" -> Planner
    | Some "executionStats" -> Stats
    | Some "allPlansExecution" | None -> All_plans
    | Some other -> Refused.refuse 2 "Enumeration value '%s' for field 'explain.verbosity' is not a valid value." other
  in
  let cmd = Fields.object_ ask.cmd ask.name in
  (match Fields.text cmd "$db" with
   | Some db when db <> ask.db -> Refused.refuse 73 "Mismatched $db in explain command. Expected %s but got %s" ask.db db
   | _ -> ());
  let is_strict = Stable.is_strict ask.cmd in
  let ask = { ask with cmd; name = (match cmd with Document ((name, _) :: _) -> name | _ -> "") } in
  check ~fields_of ask;
  if is_strict then Stable.check_inside ~name:ask.name cmd;
  explain ask ~verbosity
