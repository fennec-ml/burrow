open Burrow
open Query

type latency = { mutable micros : int; mutable ops : int }
type command = { latency : latency; mutable total : int; mutable failed : int }

type t = {
  reads : latency;
  writes : latency;
  others : latency;
  transactions : latency;
  commands : (string, command) Hashtbl.t;
  mutable unknown : int; (* commands that there are not *)
  mutable refused : int; (* commands, and single writes of them *)
  mutable returned : int;
  mutable inserted : int;
  mutable updated : int;
  mutable deleted : int;
  mutable keys : int;
  mutable documents : int;
  mutable scans : int; (* of whole collections *)
  mutable tails : int; (* those among them that wait for more *)
  mutable sorts : int; (* by no index *)
  mutable duplicates : int;
  mutable conflicts : int;
  mutable late : int;
  mutable begun : int;
  mutable committed : int;
}

let none () =
  let nothing () = { micros = 0; ops = 0 } in
  { reads = nothing (); writes = nothing (); others = nothing (); transactions = nothing (); commands = Hashtbl.create 32; unknown = 0; refused = 0; returned = 0;
    inserted = 0; updated = 0; deleted = 0; keys = 0; documents = 0; scans = 0; tails = 0; sorts = 0; duplicates = 0; conflicts = 0; late = 0; begun = 0; committed = 0 }

let took latency seconds =
  latency.micros <- latency.micros + int_of_float (seconds *. 1_000_000.);
  latency.ops <- latency.ops + 1

(* ---- commands --------------------------------------------------------------------------------------------- *)

type sort = Reads | Writes | Others

let sort_of = function
  | "find" | "aggregate" | "count" | "distinct" | "getMore" -> Reads
  | "insert" | "update" | "delete" | "findAndModify" | "bulkWrite" -> Writes
  | _ -> Others

let latency_of t name = match sort_of name with Reads -> t.reads | Writes -> t.writes | Others -> t.others

let command t name =
  match Hashtbl.find_opt t.commands name with
  | Some command -> command
  | None ->
    let command = { latency = latency_of t name; total = 0; failed = 0 } in
    Hashtbl.replace t.commands name command;
    command

let is_whole (plan : _ Plan.t) = match plan.scans with [ { source = Records; _ } as scan ] -> Plan.is_everything scan | _ -> false

let read t effort =
  t.keys <- t.keys + Effort.keys effort;
  t.documents <- t.documents + Effort.documents effort

let went_on t efforts = List.iter (read t) efforts

let looked t ~tailable efforts =
  let look (look : Effort.look) =
    if is_whole look.plan then begin
      t.scans <- t.scans + look.times;
      if tailable then t.tails <- t.tails + look.times
    end;
    if not look.plan.sorted then t.sorts <- t.sorts + 1
  in
  went_on t efforts;
  List.iter (fun effort -> List.iter look (Effort.looks effort)) efforts

let changed t ~name (answer : Answer.t) =
  let n = Answer.number "n" answer in
  match name with
  | "insert" -> t.inserted <- t.inserted + n
  | "update" -> let is_new = match Answer.found "upserted" answer with Some (Array l) -> List.length l | _ -> 0 in t.updated <- t.updated + n - is_new
  | "delete" -> t.deleted <- t.deleted + n
  | "findAndModify" ->
    let last = Option.value ~default:Bson.Null (Answer.found "lastErrorObject" answer) in
    let n = Option.value ~default:0 (Bson.get_int last "n") in
    if Bson.get last "updatedExisting" = None then t.deleted <- t.deleted + n
    else if Bson.get last "upserted" = None then t.updated <- t.updated + n
  | "bulkWrite" ->
    t.inserted <- t.inserted + Answer.number "nInserted" answer;
    t.updated <- t.updated + Answer.number "nMatched" answer;
    t.deleted <- t.deleted + Answer.number "nDeleted" answer
  | _ -> ()

let refused t ~name code =
  t.refused <- t.refused + 1;
  match code with
  | 50 -> t.late <- t.late + 1
  | 112 -> t.conflicts <- t.conflicts + 1
  | 11000 when name = "insert" -> t.duplicates <- t.duplicates + 1
  | _ -> ()

let errors answer = match Answer.found "writeErrors" answer with Some (Array errors) -> List.filter_map (fun e -> Bson.get_int e "code") errors | _ -> []

let answered t name answer ~seconds =
  match name with
  | None -> t.unknown <- t.unknown + 1; took t.others seconds
  | Some name ->
    let command = command t name in
    command.total <- command.total + 1;
    took command.latency seconds;
    if Answer.is_refused answer then begin
      command.failed <- command.failed + 1;
      refused t ~name (Answer.number "code" answer)
    end
    else begin
      Option.iter (fun n -> t.returned <- t.returned + n) (Answer.returned ~name answer);
      changed t ~name answer;
      List.iter (refused t ~name) (errors answer)
    end

(* ---- transactions ----------------------------------------------------------------------------------------- *)

let begun t = t.begun <- t.begun + 1
let is_over t ~since = took t.transactions (Unix.gettimeofday () -. since)
let aborted = is_over
let committed t ~since = t.committed <- t.committed + 1; is_over t ~since

(* ---- as they are shown -------------------------------------------------------------------------------------- *)

let long n = Bson.Int64 (Int64.of_int n)
let longs numbers = Bson.doc (List.map (fun (name, n) -> (name, long n)) numbers)

(* one that has begun and is neither open nor committed was given up, by whomever *)
let transactions t ~open_ ~active =
  longs
    [ ("currentActive", active); ("currentInactive", open_ - active); ("currentOpen", open_); ("totalAborted", t.begun - t.committed - open_);
      ("totalCommitted", t.committed); ("totalStarted", t.begun) ]

let asserts t =
  let none name = (name, Bson.Int 0) in
  Bson.doc [ none "regular"; none "warning"; none "msg"; ("user", Int t.refused); none "tripwire"; none "rollovers" ]

let latencies t =
  let one l = longs [ ("latency", l.micros); ("ops", l.ops) ] in
  Bson.doc [ ("reads", one t.reads); ("writes", one t.writes); ("commands", one t.others); ("transactions", one t.transactions) ]

let bson t ~commands ~cursors ~expired =
  let of_command name =
    let total, failed = match Hashtbl.find_opt t.commands name with Some c -> (c.total, c.failed) | None -> (0, 0) in
    (name, longs [ ("failed", failed); ("total", total) ])
  in
  let scans = longs [ ("nonTailable", t.scans - t.tails); ("total", t.scans) ] in
  let looks = [ ("scanned", long t.keys); ("scannedObjects", long t.documents); ("collectionScans", scans) ] in
  Bson.doc
    [ ("commands", Bson.doc (("<UNKNOWN>", long t.unknown) :: List.map of_command commands)); ("cursor", cursors);
      ("document", longs [ ("deleted", t.deleted); ("inserted", t.inserted); ("returned", t.returned); ("updated", t.updated) ]);
      ("operation",
       longs
         [ ("insertFailedDueToDuplicateKeyError", t.duplicates); ("killedDueToMaxTimeMSExpired", t.late); ("scanAndOrder", t.sorts);
           ("writeConflicts", t.conflicts) ]);
      ("queryExecutor", Bson.doc looks); ("ttl", expired) ]
