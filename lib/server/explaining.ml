open Burrow
open Query

let fields = Fields.[ ("explain", Object); ("verbosity", Text) ]
let explained = [ "find"; "count"; "distinct"; "aggregate"; "update"; "delete"; "findAndModify"; "findandmodify" ]

(* what a command looks for first, which is what an index can help with *)
let first_find ask found name cmd =
  let doc = Fields.object_ cmd and first name = match Fields.list cmd name with d :: _ -> d | [] -> Bson.Document [] in
  let find ?(sort = Bson.Document []) ?limit selector : Aggregate.find = { selector; sort; skip = 0; limit } in
  match name with
  | "find" -> find (doc "filter") ~sort:(Hint.order (Option.map snd found) (Bson.get cmd "hint") (doc "sort")) ?limit:(Fields.number cmd "limit")
  | "update" -> find (Fields.object_ (first "updates") "q")
  | "delete" -> find (Fields.object_ (first "deletes") "q")
  | "aggregate" -> (
    let indexes = Option.map (fun (_, c) -> Engine.indexes c) found in
    match Fields.list cmd "pipeline" with
    | Document [ ("$changeStream", _) ] :: _ -> Refused.refuse 20 "Cannot explain a change stream"
    | stages -> fst (Aggregate.split (Aggregate.compile ?vars:(Ask.vars ask cmd) ?indexes stages)))
  | _ -> find (doc "query") ~sort:(doc "sort")

(* how much a command would give, without what it would write *)
let count ask e c name cmd (first : Aggregate.find) =
  let pace = Ask.pace ask in
  let writes = function Bson.Document [ (("$out" | "$merge"), _) ] -> true | _ -> false in
  match (name, first.limit) with
  | "aggregate", _ ->
    List.length (Engine.aggregate e ~pace ?vars:(Ask.vars ask cmd) c (List.filter (fun stage -> not (writes stage)) (Fields.list cmd "pipeline")))
  | _, (None | Some 0) -> Engine.count e ~pace c first.selector
  | _, limit ->
    let cursor = Engine.cursor e ?limit ~fields:(Bson.doc [ ("_id", Int 1) ]) c first.selector in
    let rec go n = if Engine.at_end cursor then n else go (n + List.length (Engine.next_encoded ~pace cursor ~docs:1000 ~bytes:max_int)) in
    go 0

let ran ask found name cmd first =
  let start = Unix.gettimeofday () in
  let n = match found with Some (e, c) -> count ask e c name cmd first | None -> 0 in
  let ms = int_of_float ((Unix.gettimeofday () -. start) *. 1000.) in
  ("executionStats", Bson.doc [ ("executionSuccess", Bool true); ("nReturned", Int n); ("executionTimeMillis", Int ms) ])

let explain (ask : Ask.t) cmd ~verbosity =
  let name, coll = match cmd with Bson.Document ((name, coll) :: _) -> (name, coll) | _ -> ("", Null) in
  let coll = Ask.collection_name ask (Some coll) in
  let found = Ask.existing ask coll in
  let first = first_find ask found name cmd in
  let plan =
    match found with
    | Some (e, c) -> Engine.explain e ~sort:first.sort ?limit:first.limit c first.selector
    | None -> ignore (Matcher.compile first.selector); Bson.doc [ ("stage", Bson.str "EOF") ]
  in
  let planner =
    Bson.doc
      [ ("namespace", String (Ask.namespace ask coll)); ("parsedQuery", first.selector); ("indexFilterSet", Bool false); ("winningPlan", plan);
        ("rejectedPlans", Array []) ]
  in
  Answer.values
    ([ ("explainVersion", Bson.str "1"); ("queryPlanner", planner) ]
    @ (if verbosity = "queryPlanner" then [] else [ ran ask found name cmd first ])
    @ [ ("command", cmd); ("serverInfo", Status.about ask) ])

let verbosities = [ "queryPlanner"; "executionStats"; "allPlansExecution" ]

let check ~fields_of cmd =
  let name = match cmd with Bson.Document ((name, _) :: _) -> name | _ -> "" in
  match fields_of name with
  | None -> Refused.refuse 59 "Explain failed due to unknown command: %s" name
  | Some _ when not (List.mem name explained) -> Refused.refuse 20 "Cannot explain cmd: %s" name
  | Some fields -> Fields.check fields name cmd

let run ~fields_of (ask : Ask.t) =
  let verbosity = Option.value ~default:"allPlansExecution" (Fields.text ask.cmd "verbosity") in
  if not (List.mem verbosity verbosities) then Refused.refuse 2 "Enumeration value '%s' for field 'explain.verbosity' is not a valid value." verbosity;
  let cmd = Fields.object_ ask.cmd ask.name in
  (match Fields.text cmd "$db" with
   | Some db when db <> ask.db -> Refused.refuse 73 "Mismatched $db in explain command. Expected %s but got %s" ask.db db
   | _ -> ());
  check ~fields_of cmd;
  explain ask cmd ~verbosity
