open Burrow
open Query

let fields = Fields.[ ("verbosity", Text) ]
let explained = [ "find"; "count"; "distinct"; "aggregate"; "update"; "delete"; "findAndModify"; "findandmodify" ]

(* what a command looks for first, which is what an index can help with *)
let head name cmd =
  let doc = Fields.object_ cmd and first name = match Fields.list cmd name with d :: _ -> d | [] -> Bson.Document [] in
  let find ?(sort = Bson.Document []) ?limit selector : Aggregate.head = { selector; sort; skip = 0; limit; rest = [] } in
  match name with
  | "find" -> find (doc "filter") ~sort:(Hint.order (Bson.get cmd "hint") (doc "sort")) ?limit:(Fields.number cmd "limit")
  | "update" -> find (Fields.object_ (first "updates") "q")
  | "delete" -> find (Fields.object_ (first "deletes") "q")
  | "aggregate" -> (
    match Fields.list cmd "pipeline" with
    | Document [ ("$changeStream", _) ] :: _ -> Refused.refuse 20 "Cannot explain a change stream"
    | stages -> Aggregate.split stages)
  | _ -> find (doc "query") ~sort:(doc "sort")

(* how much a command would give, without what it would write *)
let count ask e c name cmd (head : Aggregate.head) =
  let pace = Ask.pace ask in
  match (name, head.limit) with
  | "aggregate", _ -> List.length (Engine.aggregate e ~pace c (fst (Output.split (Fields.list cmd "pipeline"))))
  | _, (None | Some 0) -> Engine.count e ~pace c head.selector
  | _, limit ->
    let cursor = Engine.cursor e ?limit ~fields:(Bson.doc [ ("_id", Int 1) ]) c head.selector in
    let rec go n = if Engine.at_end cursor then n else go (n + List.length (Engine.next_encoded ~pace cursor ~docs:1000 ~bytes:max_int)) in
    go 0

let ran ask found name cmd head =
  let start = Unix.gettimeofday () in
  let n = match found with Some (e, c) -> count ask e c name cmd head | None -> 0 in
  let ms = int_of_float ((Unix.gettimeofday () -. start) *. 1000.) in
  ("executionStats", Bson.doc [ ("executionSuccess", Bool true); ("nReturned", Int n); ("executionTimeMillis", Int ms) ])

let explain (ask : Ask.t) cmd ~verbosity =
  let name, coll = match cmd with Bson.Document ((name, coll) :: _) -> (name, coll) | _ -> ("", Null) in
  let coll = Ask.collection_name ask (Some coll) in
  let head = head name cmd and found = Ask.existing ask coll in
  let plan =
    match found with
    | Some (e, c) -> Engine.explain e ~sort:head.sort ?limit:head.limit c head.selector
    | None -> ignore (Matcher.compile head.selector); Bson.doc [ ("stage", Bson.str "EOF") ]
  in
  let planner =
    Bson.doc
      [ ("namespace", String (Ask.namespace ask coll)); ("parsedQuery", head.selector); ("indexFilterSet", Bool false); ("winningPlan", plan);
        ("rejectedPlans", Array []) ]
  in
  Answer.values
    ([ ("explainVersion", Bson.str "1"); ("queryPlanner", planner) ]
    @ (if verbosity = "queryPlanner" then [] else [ ran ask found name cmd head ])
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
