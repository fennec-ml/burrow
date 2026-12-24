open Burrow

type t = {
  op : string;
  db : string;
  ns : string;
  command : Bson.t;
  origin : Bson.t option;
  seconds : float;
  stages : Stages.t option;
  keys : int;
  documents : int;
  returned : int option;
  counted : (string * Bson.t) list;
  length : int option;
  failed : Answer.error option;
}

(* what looks for documents, and what else a profiler records *)
let looking = [ "find"; "aggregate"; "count"; "distinct"; "getMore"; "update"; "delete"; "findAndModify"; "findandmodify" ]

let others =
  [ "insert"; "killCursors"; "bulkWrite"; "mapReduce"; "mapreduce"; "create"; "collMod"; "convertToCapped"; "cloneCollectionAsCapped"; "drop";
    "renameCollection"; "createIndexes"; "listIndexes"; "dropIndexes"; "deleteIndexes"; "collStats"; "collstats"; "dbStats"; "dbstats"; "compact";
    "planCacheClear"; "explain" ]

let is_recorded name = List.mem name looking || List.mem name others

(* ---- what the answer says ------------------------------------------------------------------------------- *)

let is_change name = name = "findAndModify" || name = "findandmodify"
let count name n = (name, Bson.Int n)

(* The index of the [_id] is that of the documents themselves here, and one of its entries comes and goes with each. *)
let inserted effort n = count "ninserted" n :: if n > 0 then [ count "keysInserted" (n + Effort.entered effort) ] else []
let removed effort n = count "ndeleted" n :: if n > 0 then [ count "keysDeleted" (n + Effort.left effort) ] else []

let updated effort ~matched ~modified ~is_new =
  let keys =
    if modified > 0 then [ count "keysInserted" (Effort.entered effort); count "keysDeleted" (Effort.left effort) ]
    else if is_new then [ count "keysInserted" (1 + Effort.entered effort) ]
    else []
  in
  [ count "nMatched" matched; count "nModified" modified; count "nUpserted" (Bool.to_int is_new) ] @ keys

let changes (ask : Ask.t) answer effort =
  match ask.name with
  | "insert" -> inserted effort (Answer.number "n" answer)
  | name when is_change name ->
    let last = Option.value ~default:Bson.Null (Answer.found "lastErrorObject" answer) in
    let n = Option.value ~default:0 (Bson.get_int last "n") and is_new = Bson.get last "upserted" <> None in
    if Fields.flag ask.cmd "remove" then removed effort n
    else let matched = if is_new then 0 else n in updated effort ~matched ~modified:(min matched (Effort.written effort)) ~is_new
  | _ -> []

(* ---- how it was found -------------------------------------------------------------------------------------- *)

type found = { stages : Stages.t option; keys : int; documents : int }

let nowhere = { stages = None; keys = 0; documents = 0 }

(* What was refused before it looked for something has no plan, and nor has a pipeline that begins with something else than a
   collection. *)
let found (ask : Ask.t) effort ~given ~failed asked_of =
  let looks = Effort.looks effort in
  let shown () =
    let asked = asked_of () in
    let plan = match looks with look :: _ -> Some look.plan | [] -> Asked.plan ask asked in
    Asked.stages asked ~work:{ looks; given } plan
  in
  if failed <> None && List.is_empty looks then nowhere
  else
    match shown () with
    | stages -> let keys, documents = Stages.examined stages effort in { stages = Some stages; keys; documents }
    | exception e when Answer.error e <> None -> { stages = None; keys = Effort.keys effort; documents = Effort.documents effort }

let examined found =
  let sorts = Option.fold ~none:false ~some:Stages.sorts found.stages in
  [ count "keysExamined" found.keys; count "docsExamined" found.documents ] @ if sorts then [ ("hasSortStage", Bson.Bool true) ] else []

(* ---- a whole command ------------------------------------------------------------------------------------------ *)

let kind = function "find" -> "query" | "getMore" -> "getmore" | "insert" -> "insert" | "update" -> "update" | "delete" -> "remove" | _ -> "command"

let namespace (ask : Ask.t) =
  match (ask.name, ask.cmd) with
  | "renameCollection", Document ((_, String ns) :: _) -> ns
  | "getMore", cmd -> Ask.namespace ask (Option.value ~default:"" (Fields.text cmd "collection"))
  | "explain", Document ((_, Document ((_, String name) :: _)) :: _) | _, Document ((_, String name) :: _) -> Ask.namespace ask name
  | "aggregate", _ -> Ask.namespace ask "$cmd.aggregate"
  | _ -> ask.db

let database ns = match String.index_opt ns '.' with Some i -> String.sub ns 0 i | None -> ns

(* the documents come beside the command *)
let without_documents (ask : Ask.t) = if ask.name = "insert" then Bson.Document (List.filter (fun (name, _) -> name <> "documents") (Bson.fields ask.cmd)) else ask.cmd

(* The cursor that a command left open or went on with, and whether it is over. *)
let about_cursor (ask : Ask.t) (answer : Answer.t) =
  let asked = match (ask.name, ask.cmd) with "getMore", Document ((_, (Int64 _ as id)) :: _) -> [ ("cursorid", id) ] | _ -> [] in
  match List.assoc_opt "cursor" answer with
  | Some (Parts cursor) when List.mem ask.name looking -> (
    match List.assoc_opt "id" cursor with
    | Some (Value (Int64 0L)) -> (asked, [ ("cursorExhausted", Bson.Bool true) ])
    | Some (Value id) -> ([ ("cursorid", id) ], [])
    | _ -> (asked, []))
  | _ -> (asked, [])

(* the command that said what is looked for *)
let asked_by (ask : Ask.t) () =
  match (Seen.origin ask.seen, ask.name) with
  | Some (Document ((name, _) :: _) as cmd), _ -> Asked.of_command { ask with cmd; name }
  | _, "update" -> Asked.of_statement ask (List.hd (Fields.list ask.cmd "updates"))
  | _, "delete" -> Asked.of_statement ask (List.hd (Fields.list ask.cmd "deletes"))
  | _ -> Asked.of_command ask

let given (ask : Ask.t) answer =
  match ask.name with "count" | "update" | "delete" -> Answer.number "n" answer | name -> Option.value ~default:0 (Answer.returned ~name answer)

let whole (ask : Ask.t) result ~seconds =
  let effort = Ask.effort ask and ns = namespace ask in
  let answer = Result.value ~default:[] result in
  let length = match result with Ok answer -> answer | Error e -> Answer.refused e in
  let looks = List.mem ask.name looking and failed = Result.fold ~ok:(fun _ -> None) ~error:Option.some result in
  let found = if looks then found ask effort ~given:(given ask answer) ~failed (asked_by ask) else nowhere in
  let returned = if failed = None then Answer.returned ~name:ask.name answer else None and cursor, ended = about_cursor ask answer in
  let batches = if ask.name = "find" || ask.name = "getMore" then [ count "nBatches" 1 ] else [] in
  let read = if looks then cursor @ examined found else [] in
  { op = kind ask.name; db = database ns; ns; command = without_documents ask; origin = Seen.origin ask.seen; seconds; stages = found.stages; keys = found.keys;
    documents = found.documents; returned; length = Some (Frame.size length); failed;
    counted = (if failed = None then read @ changes ask answer effort @ batches @ ended else []) }

(* ---- one statement of it --------------------------------------------------------------------------------------- *)

(* As MongoDB writes it, whatever the order of its parts was: with what counts where nothing was said, and the name of an index as one. *)
let written names ~usual s =
  let value name =
    match Bson.get s name with
    | None -> Option.map (fun flag -> Bson.Bool flag) (List.assoc_opt name usual)
    | Some (String _ as index) when name = "hint" -> Some (Bson.doc [ ("$hint", index) ])
    | v -> v
  in
  Bson.Document (List.filter_map (fun name -> Option.map (fun v -> (name, v)) (value name)) names)

let once = ("multi", false) and only_there = ("upsert", false)
let update = written [ "q"; "u"; "c"; "sort"; "arrayFilters"; "hint"; "multi"; "upsert"; "upsertSupplied"; "collation" ] ~usual:[ once; only_there ]
let delete = written [ "q"; "limit"; "hint"; "collation" ] ~usual:[]

let in_bulk : Bson.t -> Bson.t = function
  | Document [ insert; ("document", doc) ] -> Document [ insert; ("documents", Array [ doc ]) ]
  | Document (("update", _) :: _) as op ->
    let names = [ "update"; "filter"; "sort"; "multi"; "updateMods"; "upsert"; "upsertSupplied"; "arrayFilters"; "hint"; "constants"; "collation" ] in
    written names ~usual:[ once; only_there ] op
  | op -> written [ "delete"; "filter"; "multi"; "hint"; "collation" ] ~usual:[ once ] op

(* as [update] and [delete] have it *)
let of_bulk op =
  let selector = Fields.object_ op "filter" and field name = Option.fold ~none:[] ~some:(fun v -> [ (name, v) ]) (Bson.get op name) in
  match op with
  | Document (("update", _) :: _) ->
    Bson.Document ([ ("q", selector); ("u", Option.value ~default:Bson.Null (Bson.get op "updateMods")) ] @ List.concat_map field [ "multi"; "upsert"; "sort"; "hint"; "collation" ])
  | _ -> Bson.Document ([ ("q", selector); ("limit", Bson.Int (if Fields.flag op "multi" then 0 else 1)) ] @ field "hint" @ field "collation")

let changed effort (s : Bson.t) (did : Retries.result) =
  let is_new = did.upserted <> None in
  match s with
  | Document (("insert", _) :: _) -> inserted effort did.n
  | s when Fields.there s "u" || Fields.there s "updateMods" -> updated effort ~matched:(if is_new then 0 else did.n) ~modified:did.modified ~is_new
  | _ -> removed effort did.n

let of_statement (ask : Ask.t) ~op ~shown ~s (seen : Seen.statement) =
  let did, failed = match seen.result with Ok did -> (Some did, None) | Error e -> (None, Some e) in
  let given = match did with Some { n; upserted = None; _ } -> n | _ -> 0 in
  let looks = match shown with Bson.Document (("insert", _) :: _) -> false | _ -> true in
  let found = if looks then found ask seen.effort ~given ~failed (fun () -> Asked.of_statement ask s) else nowhere in
  let read = if looks then examined found else [] and ns = namespace ask in
  { op; db = database ns; ns; command = shown; origin = None; seconds = seen.seconds; stages = found.stages; keys = found.keys; documents = found.documents;
    returned = None; length = None; failed; counted = Option.fold ~none:[] ~some:(fun did -> read @ changed seen.effort shown did) did }

let of_list (ask : Ask.t) ~op ~shown statements =
  let statements = Array.of_list statements in
  List.map (fun (seen : Seen.statement) -> let s = statements.(seen.index) in of_statement ask ~op ~shown:(shown s) ~s seen) (Seen.statements ask.seen)

let of_bulk_write (ask : Ask.t) =
  let ops = Array.of_list (Fields.list ask.cmd "ops") and places = Array.of_list (Fields.list ask.cmd "nsInfo") in
  let one (seen : Seen.statement) =
    let op = ops.(seen.index) in
    let place = match op with Document ((_, v) :: _) -> Option.value ~default:0 (Fields.whole v) | _ -> 0 in
    let ns = Option.value ~default:"" (Fields.text places.(place) "ns") in
    let db = database ns in
    let name = String.sub ns (String.length db + 1) (String.length ns - String.length db - 1) in
    of_statement { ask with db; cmd = Bson.doc [ ("bulkWrite", String name) ] } ~op:"bulkWrite" ~shown:(in_bulk op) ~s:(of_bulk op) seen
  in
  List.map one (Seen.statements ask.seen)

let of_command (ask : Ask.t) result ~seconds =
  let all =
    match (Seen.statements ask.seen, ask.name) with
    | [], _ -> [ whole ask result ~seconds ]
    | _, "update" -> of_list ask ~op:"update" ~shown:update (Fields.list ask.cmd "updates")
    | _, "delete" -> of_list ask ~op:"remove" ~shown:delete (Fields.list ask.cmd "deletes")
    | _ -> of_bulk_write ask
  in
  (* MongoDB does not call these an operation if they are refused before they have begun *)
  let begin_late = [ "insert"; "update"; "delete"; "bulkWrite"; "aggregate"; "getMore"; "create"; "collMod" ] in
  let has_begun t = t.failed = None || t.stages <> None || not (List.mem ask.name begin_late) in
  List.filter has_begun all

(* ---- as it is recorded ---------------------------------------------------------------------------------------------- *)

let largest = 50 * 1024

let shown command =
  if Codec.length command <= largest then command
  else
    let comment = Option.fold ~none:[] ~some:(fun v -> [ ("comment", v) ]) (Bson.get command "comment") in
    Bson.doc (("$truncated", Bson.String (Query.Message.brief ~most:largest command)) :: comment)

let failure (e : Answer.error) =
  [ ("ok", Bson.Float 0.); ("errMsg", Bson.String e.why); ("errName", String (Codes.name e.code)); ("errCode", Int e.code) ]

let who (ask : Ask.t) =
  let address = ask.peer.address in
  let program = Option.bind (Option.bind ask.peer.program (fun p -> Bson.get p "application")) (fun application -> Bson.get application "name") in
  let account = Option.map (fun (a : Account.t) -> (a, Account.shown ~db:a.db a.name)) ask.peer.account in
  [ ("client", Bson.String (match String.rindex_opt address ':' with Some i -> String.sub address 0 i | None -> address)) ]
  @ Option.fold ~none:[] ~some:(fun name -> [ ("appName", name) ]) program
  @ [ ("allUsers", Bson.Array (Option.fold ~none:[] ~some:(fun (a, _) -> [ Account.bson a ]) account)); ("user", String (Option.fold ~none:"" ~some:snd account)) ]

let document (ask : Ask.t) t =
  let given name = Option.fold ~none:[] ~some:(fun v -> [ (name, v) ]) in
  Bson.Document
    ([ ("op", Bson.String t.op); ("ns", String t.ns); ("command", shown t.command) ]
    @ given "originatingCommand" (Option.map shown t.origin)
    @ [ count "opid" (Running.id ask.running) ] @ t.counted @ [ count "numYield" 0 ]
    @ given "nreturned" (Option.map (fun n -> Bson.Int n) t.returned)
    @ Option.fold ~none:[] ~some:failure t.failed
    @ Option.fold ~none:[] ~some:(fun n -> [ count "responseLength" n; ("protocol", Bson.String "op_msg") ]) t.length
    @ [ count "millis" (int_of_float (t.seconds *. 1000.)) ]
    @ given "planSummary" (Option.map (fun stages -> Bson.String (Stages.summary stages)) t.stages)
    @ given "execStats" (if t.failed = None then Option.map (Stages.executed ~named:false) t.stages else None)
    @ [ ("ts", Answer.now ()) ] @ who ask)
