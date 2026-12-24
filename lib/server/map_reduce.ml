open Burrow
open Query

(* As with MongoDB it is an aggregation, with an expression and an accumulator of its own: so whatever that can do is done here too. *)

let fields =
  Fields.
    [ ("map", Any); ("reduce", Any); ("out", Any); ("query", Object); ("sort", Object); ("collation", Object); ("limit", Number); ("finalize", Any);
      ("scope", Any); ("jsMode", Flag); ("verbose", Flag); ("bypassDocumentValidation", Flag) ]

(* ---- what it is asked for ---------------------------------------------------------------------------- *)

type into = { how : string; db : string option; name : string }
type out = Inline | Into of into

let ways = [ "replace"; "merge"; "reduce" ]
let internal why = "MapReduce internal error :: caused by :: " ^ why

let no_shards how =
  Refused.refuse 72 "%s"
    (internal
       (if how = "replace" then
          "Combination of 'out.sharded' and 'replace' output mode is not supported. Cannot replace an existing sharded collection or create a new sharded \
           collection. Please create the sharded collection first and use a different output mode or consider using an unsharded collection."
        else "Cannot use mapReduce to create a new sharded collection. Please create and shard the target collection before proceeding."))

let read_into spec =
  let is_true name = match Bson.get spec name with None -> false | Some (Bool true) -> true | Some _ -> Refused.refuse 2 "%s field value must be true" name in
  let named (name, v) = if List.mem name ways then Some (name, v) else None in
  let is_known (name, _) = List.mem name ("db" :: "sharded" :: "nonAtomic" :: ways) in
  let db =
    match Bson.get spec "db" with None -> None | Some (String db) -> Some db | Some _ -> Refused.refuse 2 "db field value must be string"
  in
  let is_sharded = is_true "sharded" in
  ignore (is_true "nonAtomic");
  match List.filter_map named (Bson.fields spec) with
  | [] -> Refused.refuse 2 "'out' requires 'replace', 'merge' or 'reduce'"
  | (how, String name) :: others ->
    if others <> [] || not (List.for_all is_known (Bson.fields spec)) then
      Refused.refuse 2 "'out' supports only output type with collection name, optional 'sharded' and optional 'db'";
    if is_sharded then no_shards how;
    { how; db; name }
  | (how, _) :: _ -> Refused.refuse 2 "'%s' supports only string consisting of output collection name" how

let check_name (ask : Ask.t) { db; name; _ } =
  let db = Option.value ~default:ask.db db in
  if db = "" || name = "" then Refused.refuse 73 "Namespace %sis not a valid collection name" (if name = "" then db else db ^ "." ^ name);
  if name.[0] = '.' then Refused.refuse 73 "Collection names cannot start with '.': %s" name;
  if String.starts_with ~prefix:"system." name then Refused.refuse 17385 "Can't output mapReduce results to special collection %s" name;
  if List.mem db [ "admin"; "config"; "local" ] then Refused.refuse 115 "cannot target internal database as output"

let out (ask : Ask.t) =
  match Bson.get ask.cmd "out" with
  | Some (String name) -> Into { how = "replace"; db = None; name }
  | Some (Document _ as spec) -> (
    match Bson.get spec "inline" with
    | Some v when Fields.is_number v && Bson.as_float v = Some 1. ->
      if List.length (Bson.fields spec) > 1 then Refused.refuse 72 "'inline' must be specified alone" else Inline
    | Some _ -> Refused.refuse 2 "'inline' takes only numeric '1'"
    | None -> Into (read_into spec))
  | _ -> Refused.refuse 2 "'out' must be either a string or an object"

let text (ask : Ask.t) name =
  match Bson.get ask.cmd name with
  | Some (String text | Code text) -> text
  | _ -> Refused.refuse 2 "'%s' must be of string or code type" name

let scope (ask : Ask.t) =
  match Bson.get ask.cmd "scope" with None | Some Null -> [] | Some (Document all) -> all | Some _ -> Refused.refuse 2 "'scope' must be an object"

let limit (ask : Ask.t) =
  let positive n = if n <= 0 then Refused.refuse 15958 "The limit specified to mapReduce must be positive" else n in
  Option.map positive (Fields.number ask.cmd "limit")

(* ---- as stages ------------------------------------------------------------------------------------------- *)

let calls body args = Bson.doc [ ("value", Bson.doc [ ("$function", Bson.doc [ ("body", String body); ("args", Array args); ("lang", String "js") ]) ]) ]

(* The value that is there goes through [reduce] with the new one, and through [finalize] once more. *)
let last (ask : Ask.t) ~reduce ~finalize { how; db; name } =
  let into = Bson.doc [ ("db", String (Option.value ~default:ask.db db)); ("coll", String name) ] in
  let merge matched =
    Bson.doc [ ("$merge", Bson.doc [ ("into", into); ("on", String "_id"); ("whenMatched", matched); ("whenNotMatched", String "insert") ]) ]
  in
  let both = Bson.Array [ String "$value"; String "$$new.value" ] in
  match how with
  | "replace" -> Bson.doc [ ("$out", into) ]
  | "merge" -> merge (String "replace")
  | _ -> merge (Array (Bson.doc [ ("$project", calls reduce [ String "$_id"; both ]) ] :: finalize))

let stages (ask : Ask.t) =
  let map = text ask "map" in
  let reduce = text ask "reduce" in
  let out = out ask in
  let given name stage = match Fields.object_opt ask.cmd name with Some v -> [ Bson.doc [ (stage, v) ] ] | None -> [] in
  let finalize =
    match Bson.get ask.cmd "finalize" with
    | None | Some Null -> []
    | Some _ -> [ Bson.doc [ ("$project", calls (text ask "finalize") [ String "$_id"; String "$value" ]) ] ]
  in
  let emits = Bson.doc [ ("$_internalJsEmit", Bson.doc [ ("eval", String map); ("this", String "$$ROOT") ]) ] in
  let reduced = Bson.doc [ ("$_internalJsReduce", Bson.doc [ ("data", String "$emits"); ("eval", String reduce) ]) ] in
  given "query" "$match" @ given "sort" "$sort"
  @ (match limit ask with Some n -> [ Bson.doc [ ("$limit", Int n) ] ] | None -> [])
  @ [ Bson.doc [ ("$project", Bson.doc [ ("emits", emits); ("_id", Bool false) ]) ]; Bson.doc [ ("$unwind", Bson.doc [ ("path", String "$emits") ]) ];
      Bson.doc [ ("$group", Bson.doc [ ("_id", String "$emits.k"); ("value", reduced) ]) ] ]
  @ finalize
  @ match out with Inline -> [] | Into into -> check_name ask into; [ last ask ~reduce ~finalize into ]

let as_aggregate (ask : Ask.t) =
  let own = List.map fst fields in
  let is_shared (name, _) = List.mem name [ "collation"; "bypassDocumentValidation" ] || not (name = ask.name || List.mem name own) in
  let name = Option.value ~default:Bson.Null (Bson.get ask.cmd ask.name) and stages = stages ask in
  let made = [ ("aggregate", name); ("pipeline", Bson.Array stages); (Ask.scope, Document (scope ask)) ] in
  { ask with cmd = Document (made @ List.filter is_shared (Bson.fields ask.cmd)) }

let writes (ask : Ask.t) = match Bson.get ask.cmd "out" with Some (Document _ as spec) -> Bson.get spec "inline" = None | _ -> true
let databases ask = Pipelines.databases (as_aggregate ask)

(* ---- the command ------------------------------------------------------------------------------------------ *)

let no_view (_, c) =
  match Engine.kind c with
  | View _ | Series _ -> Refused.refuse 166 "mapReduce on a view is not supported"
  | Ordinary | Capped _ | Clustered _ -> ()

let understood f = try f () with Refused.Refused (code, why) -> raise (Refused.Refused (code, internal why))

(* All in one answer, [{results: [...]}], or it is refused. *)
let most = 16_793_600

let in_one docs =
  let and_ (i, size) doc = (i + 1, size + 2 + String.length (string_of_int i) + String.length doc) in
  let _, size = List.fold_left and_ (0, 19) docs in
  if size > most then Refused.refuse 10334 "mapReduce command failed :: caused by :: Size %d exceeds maximum %d" size most;
  docs

(* what only shows when it is about to write *)
let check_target (ask : Ask.t) ~ns { how; db; name } =
  let why = "Invalid collection name: " ^ name in
  if String.contains name '$' then
    Batches.during (Batches.pipeline ask ns) (fun () ->
        if how = "replace" then Refused.refuse 20 "error with target namespace: %s" why else Refused.refuse 73 "%s" why);
  let there = { ask with db = Option.value ~default:ask.db db } in
  Option.iter (fun (_, c) -> Ask.no_view there c) (Ask.existing there name)

let run (ask : Ask.t) : Answer.t =
  let made = as_aggregate ask in
  let out = out ask in
  if out = Inline && Fields.there ask.cmd "writeConcern" then Refused.refuse 72 "Command does not support writeConcern";
  let name = Ask.collection_name ask (Bson.get ask.cmd ask.name) in
  let found = Ask.existing ask name in
  Option.iter no_view found;
  (match out with Inline -> () | Into target -> check_target ask ~ns:(Ask.namespace ask name) target);
  let vars = Ask.vars made ?of_:found made.cmd and stages = Pipelines.stages made in
  understood (fun () -> ignore (Aggregate.compile ~vars stages));
  match (out, found) with
  | Inline, None -> [ ("results", Raws []) ]
  | Inline, Some ((e, _) as there) -> [ ("results", Raws (Staged.encoded made e (Staged.make made there ~vars stages) in_one)) ]
  | Into { db; name; _ }, _ ->
    Pipelines.into made ~vars found stages;
    [ Answer.value "result" (match db with Some db -> Bson.doc [ ("db", String db); ("collection", String name) ] | None -> String name) ]
