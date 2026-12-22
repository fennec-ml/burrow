open Burrow
open Query

type server = { databases : Databases.t; cursors : Cursors.t; read_only : bool; max_message_bytes : int }
type who = { user : string option; roles : Role.t list; peer : string; connection : int }

exception Denied

type ask = { server : server; who : who; db : string; name : string; cmd : Bson.t }
type reply = (string * Codec.part) list

let value name v : string * Codec.part = (name, Value v)
let values fields : reply = List.map (fun (name, v) -> value name v) fields

(* ---- where ------------------------------------------------------------------------------------- *)

let engine ask = try Databases.get ask.server.databases ask.db with Databases.Invalid_name n -> Refused.refuse 73 "Invalid database name: %S" n

(* asking for what does not exist does not make it *)
let engine_opt ask =
  if not (Databases.valid_name ask.db) then Refused.refuse 73 "Invalid database name: %S" ask.db;
  Databases.find ask.server.databases ask.db

let target ask = Args.text ask.cmd ask.name
let namespace ask name = ask.db ^ "." ^ name

let existing ask name = Option.bind (engine_opt ask) (fun e -> Option.map (fun c -> (e, c)) (Engine.collection_opt e name))

let there ask name =
  match existing ask name with Some found -> found | None -> Refused.refuse 26 "ns does not exist: %s" (namespace ask name)

let to_write ask = let e = engine ask in (e, Engine.collection e (target ask))

(* A long query must not hold up the program whose process this is: in another thread it gives way. *)
let aside f = Eio_unix.run_in_systhread ~label:"burrow query" f

(* ---- cursors -------------------------------------------------------------------------------------- *)

(* a reply holds 16 MB and a little more *)
let most_bytes = 16 * 1024 * 1024
let encoded docs = Codec.Raws docs

let batch id ns ~first ?(more = []) docs : reply =
  [ ("cursor", Parts ([ value "id" (Int64 id); value "ns" (String ns); ((if first then "firstBatch" else "nextBatch"), docs) ] @ more)) ]

let rec cut n used = function
  | doc :: rest when n > 0 ->
    let data = Codec.encode doc in
    let used = used + String.length data in
    if used > most_bytes && used > String.length data then ([], doc :: rest)
    else let taken, rest = cut (n - 1) used rest in (data :: taken, rest)
  | rest -> ([], rest)

let read (source : Cursors.source) ~docs ~wait =
  match source with
  | Query cursor -> let docs = aside (fun () -> Engine.next_encoded cursor ~docs ~bytes:most_bytes) in (encoded docs, Engine.at_end cursor, [])
  | Results r -> let taken, rest = cut docs 0 r.rest in r.rest <- rest; (encoded taken, rest = [], [])
  | Changes c ->
    let events = Changes.next c ~docs ~wait in
    (encoded (List.map Codec.encode events), Changes.at_end c, [ value "postBatchResumeToken" (Changes.resume_token c) ])

let first_batch ask ~ns ?(only = false) ~docs source =
  let batch_, at_end, more = read source ~docs ~wait:0. in
  let id = if at_end || only then 0L else Cursors.add ask.server.cursors ~ns ~user:ask.who.user source in
  batch id ns ~first:true ~more batch_

let batch_size ?(usual = 101) t = match Args.int t "batchSize" with None -> usual | Some n when n >= 0 -> n | Some _ -> Refused.refuse 51024 "BSON field 'batchSize' value must be >= 0"
let results ask ~ns docs = first_batch ask ~ns ~docs:(batch_size (Args.document ask.cmd "cursor")) (Results { rest = docs })
let all_at_once ns docs : reply = batch 0L ns ~first:true (encoded (List.map Codec.encode docs))

let get_more ask =
  let id = Option.get (Args.int64 ask.cmd "getMore") in
  let docs = match batch_size ~usual:max_int ask.cmd with 0 -> max_int | n -> n in
  let wait = match Args.int ask.cmd "maxTimeMS" with Some ms -> float_of_int ms /. 1000. | None -> 1. in
  Cursors.using ask.server.cursors ~user:ask.who.user id (fun c ->
      let docs = match c.source with Changes _ -> min docs 1000 | _ -> docs in
      let batch_, at_end, more = read c.source ~docs ~wait in
      if at_end then Cursors.remove ask.server.cursors c;
      batch (if at_end then 0L else id) c.ns ~first:false ~more batch_)

let kill_cursors ask =
  let ids = List.map (function Bson.Int64 id -> id | v -> Int64.of_int (Args.whole_number "cursors" v)) (Args.list ask.cmd "cursors") in
  let known id = Cursors.find ask.server.cursors ~user:ask.who.user id in
  let killed, unknown = List.partition (fun id -> known id <> None) ids in
  List.iter (fun id -> Option.iter (Cursors.remove ask.server.cursors) (known id)) killed;
  let ids l = Bson.Array (List.map (fun id -> Bson.Int64 id) l) in
  values [ ("cursorsKilled", ids killed); ("cursorsNotFound", ids unknown); ("cursorsAlive", ids []); ("cursorsUnknown", ids []) ]

(* ---- reading ----------------------------------------------------------------------------------------- *)

let find ask =
  Args.without_let_and_collation ask.cmd;
  let limit = Option.value ~default:0 (Args.int ask.cmd "limit") in
  let name = target ask in
  let ns = namespace ask name in
  match existing ask name with
  | None -> all_at_once ns []
  | Some (e, c) ->
    let doc = Args.document ask.cmd in
    let cursor = Engine.cursor e ~sort:(doc "sort") ?skip:(Args.int ask.cmd "skip") ~limit:(abs limit) ~fields:(doc "projection") c (doc "filter") in
    first_batch ask ~ns ~only:(limit < 0 || Args.flag ask.cmd "singleBatch") ~docs:(batch_size ask.cmd) (Query cursor)

let count ask =
  Args.without_let_and_collation ask.cmd;
  let all =
    match existing ask (target ask) with
    | None -> 0
    | Some (e, c) -> aside (fun () -> Engine.count e c (Args.document ask.cmd "query"))
  in
  let left = max 0 (all - Option.value ~default:0 (Args.int ask.cmd "skip")) in
  let n = match Args.int ask.cmd "limit" with None | Some 0 -> left | Some limit -> min left (abs limit) in
  values [ ("n", Int n) ]

let distinct ask =
  Args.without_let_and_collation ask.cmd;
  let key = Args.text ask.cmd "key" in
  match existing ask (target ask) with
  | None -> values [ ("values", Array []) ]
  | Some (e, c) -> values [ ("values", Array (aside (fun () -> Engine.distinct e c key (Args.document ask.cmd "query")))) ]

(* what explains itself is the find that a command begins with *)
let explain_find ask (inner : Bson.t) =
  let name, coll = match inner with Document ((name, String coll) :: _) -> (name, coll) | _ -> Refused.refuse 9 "explain needs a command" in
  let doc = Args.document inner in
  let first name = match Args.list inner name with d :: _ -> d | [] -> Bson.Document [] in
  let selector, sort, limit =
    match name with
    | "find" -> (doc "filter", doc "sort", Args.int inner "limit")
    | "count" | "distinct" | "findAndModify" -> (doc "query", doc "sort", None)
    | "update" -> (Args.document (first "updates") "q", Document [], None)
    | "delete" -> (Args.document (first "deletes") "q", Document [], None)
    | "aggregate" ->
      let head = Aggregate.split (Args.list inner "pipeline") in
      (head.selector, head.sort, head.limit)
    | _ -> Refused.refuse 59 "Explain failed due to unknown command: %s" name
  in
  let found = existing ask coll in
  let plan = match found with Some (e, c) -> Engine.explain e ~sort ?limit c selector | None -> Bson.doc [ ("stage", Bson.str "EOF") ] in
  let planner =
    Bson.doc [ ("namespace", String (namespace ask coll)); ("parsedQuery", selector); ("winningPlan", plan); ("rejectedPlans", Array []) ]
  in
  let ran =
    if Option.value ~default:"queryPlanner" (Bson.get_string ask.cmd "verbosity") = "queryPlanner" then []
    else
      let start = Unix.gettimeofday () in
      let n =
        match (found, limit) with
        | None, _ -> 0
        | Some (e, c), (None | Some 0) -> aside (fun () -> Engine.count e c selector)
        | Some (e, c), limit -> aside (fun () -> List.length (Engine.find e ~sort ?limit c selector))
      in
      let ms = int_of_float ((Unix.gettimeofday () -. start) *. 1000.) in
      [ ("executionStats", Bson.doc [ ("executionSuccess", Bool true); ("nReturned", Int n); ("executionTimeMillis", Int ms) ]) ]
  in
  values ([ ("explainVersion", Bson.str "1"); ("queryPlanner", planner) ] @ ran)

let explain ask = explain_find ask (Args.document ask.cmd "explain")

(* ---- sizes ----------------------------------------------------------------------------------------------- *)

type totals = { documents : int; bytes : int; indexes : (string * int) list }

let sizes e c = let z = Engine.sizes e c in { documents = z.documents; bytes = z.bytes; indexes = z.index_bytes }
let sum = List.fold_left (fun n (_, m) -> n + m) 0
let average t = if t.documents = 0 then 0 else t.bytes / t.documents

let collection_stats t : (string * Bson.t) list =
  [ ("size", Int t.bytes); ("count", Int t.documents); ("avgObjSize", Int (average t)); ("storageSize", Int t.bytes); ("capped", Bool false);
    ("nindexes", Int (1 + List.length t.indexes)); ("totalIndexSize", Int (sum t.indexes)); ("totalSize", Int (t.bytes + sum t.indexes));
    ("indexSizes", Document (("_id_", Bson.Int 0) :: List.map (fun (name, n) -> (name, Bson.Int n)) t.indexes)) ]

let nothing = { documents = 0; bytes = 0; indexes = [] }

let coll_stats ask =
  let name = target ask in
  let t = match existing ask name with Some (e, c) -> sizes e c | None -> nothing in
  values (("ns", Bson.str (namespace ask name)) :: collection_stats t)

let db_stats ask =
  let all = match engine_opt ask with None -> [] | Some e -> List.map (fun name -> sizes e (Engine.collection e name)) (Engine.collection_names e) in
  let total f = List.fold_left (fun n t -> n + f t) 0 all in
  let bytes = total (fun t -> t.bytes) and documents = total (fun t -> t.documents) and index_bytes = total (fun t -> sum t.indexes) in
  values
    [ ("db", String ask.db); ("collections", Int (List.length all)); ("views", Int 0); ("objects", Int documents);
      ("avgObjSize", Int (if documents = 0 then 0 else bytes / documents)); ("dataSize", Int bytes); ("storageSize", Int bytes);
      ("indexes", Int (total (fun t -> 1 + List.length t.indexes))); ("indexSize", Int index_bytes); ("totalSize", Int (bytes + index_bytes)) ]

(* ---- pipelines --------------------------------------------------------------------------------------------- *)

let pipeline ask = Args.list ask.cmd "pipeline"
let over docs stages = List.of_seq (Aggregate.run (Aggregate.compile stages) (List.to_seq docs))
let id_index = Bson.doc [ ("v", Int 2); ("key", Bson.doc [ ("_id", Int 1) ]); ("name", String "_id_") ]
let described spec = Bson.Document (Key.description spec)

(* a pipeline can name the database that it is in *)
let within ask (stages : Bson.t list) =
  let place = function
    | Bson.Document [ ("db", Bson.String db); ("coll", coll) ] when db = ask.db -> coll
    | into -> into
  in
  let stage = function
    | Bson.Document [ ("$out", v) ] -> Bson.Document [ ("$out", place v) ]
    | Document [ ("$merge", Document fields) ] ->
      Document [ ("$merge", Document (List.map (fun (k, v) -> (k, if k = "into" then place v else v)) fields)) ]
    | stage -> stage
  in
  List.map stage stages

let aggregate ask =
  Args.without_let_and_collation ask.cmd;
  let only = match Bson.get ask.cmd ask.name with Some (String name) -> Some name | _ -> None in
  let ns = namespace ask (Option.value ~default:"$cmd.aggregate" only) in
  if Args.flag ask.cmd "explain" then explain_find ask ask.cmd
  else
    match (within ask (pipeline ask), only) with
    | Document [ ("$changeStream", spec) ] :: rest, _ ->
      let stream = Changes.open_ (engine ask) ~db:ask.db ~only spec rest in
      first_batch ask ~ns ~docs:(batch_size (Args.document ask.cmd "cursor")) (Changes stream)
    | Document [ ("$documents", docs) ] :: rest, None -> (
      match Expr.run (Expr.compile docs) (Document []) with
      | Array docs -> results ask ~ns (over docs rest)
      | _ -> Refused.refuse 5858203 "an array is expected for $documents")
    | _, None -> Refused.refuse 73 "a pipeline without a collection begins with $changeStream or $documents"
    | Document [ ("$collStats", spec) ] :: rest, Some name ->
      let e, c = there ask name in
      let t = sizes e c in
      let part name fields = if Bson.get spec name = None then [] else fields in
      let doc =
        [ ("ns", Bson.str ns); ("localTime", Bson.Date (Int64.of_float (Unix.gettimeofday () *. 1000.))) ]
        @ part "storageStats" [ ("storageStats", Bson.Document (collection_stats t)) ]
        @ part "count" [ ("count", Bson.Int t.documents) ]
      in
      results ask ~ns (over [ Bson.doc doc ] rest)
    | Document [ ("$indexStats", _) ] :: rest, Some name ->
      let _, c = there ask name in
      let doc spec = Bson.doc [ ("name", Option.get (Bson.get spec "name")); ("key", Option.get (Bson.get spec "key")); ("spec", spec) ] in
      results ask ~ns (over (List.map doc (id_index :: List.map described (Engine.indexes c))) rest)
    | stages, Some name -> (
      match (Output.split stages, existing ask name) with
      | (_, Some _), _ ->
        let e = engine ask in
        results ask ~ns (Engine.aggregate e (Engine.collection e name) stages)
      | (_, None), Some (e, c) -> results ask ~ns (aside (fun () -> Engine.aggregate e c stages))
      | (stages, None), None -> results ask ~ns (over [] stages))

(* ---- writing --------------------------------------------------------------------------------------------------- *)

let why = function
  | Refused.Refused (code, why) -> Some (code, why)
  | Invalid_argument why -> Some (2, why)
  | Store.Full_disk -> Some (14031, "the disk is full")
  | _ -> None

let write_error index e =
  match why e with
  | Some (code, why) -> Bson.doc [ ("index", Int index); ("code", Int code); ("errmsg", String why) ]
  | None -> raise e

let with_errors fields = function [] -> values fields | errors -> values (fields @ [ ("writeErrors", Bson.Array errors) ])
let ordered ask = Args.flag ~default:true ask.cmd "ordered"

let insert ask =
  let e, c = to_write ask in
  let results = Engine.insert_many e ~ordered:(ordered ask) c (Args.list ask.cmd "documents") in
  let errors = List.concat (List.mapi (fun i -> function Ok _ -> [] | Error e -> [ write_error i e ]) results) in
  with_errors [ ("n", Int (List.length results - List.length errors)) ] errors

(* each statement for itself *)
let each ask statements f =
  let ordered = ordered ask in
  let rec go i = function
    | [] -> []
    | s :: rest -> (
      match Args.without_let_and_collation s; f i s with
      | () -> go (i + 1) rest
      | exception e -> let error = write_error i e in error :: (if ordered then [] else go (i + 1) rest))
  in
  go 0 statements

let filters t = match Args.list t "arrayFilters" with [] -> None | l -> Some l

let change t name : Bson.t =
  match Bson.get t name with
  | Some ((Document _ | Array _) as u) -> u
  | Some v -> Args.wrong name v "object"
  | None -> Refused.refuse 40414 "BSON field '%s' is missing but a required field" name

let update ask =
  Args.without_let_and_collation ask.cmd;
  let e, c = to_write ask in
  let matched = ref 0 and modified = ref 0 and upserted = ref [] in
  let errors =
    each ask (Args.list ask.cmd "updates") (fun i s ->
        let r = Engine.update e c ~multi:(Args.flag s "multi") ~upsert:(Args.flag s "upsert") ?filters:(filters s) (Args.document s "q") (change s "u") in
        matched := !matched + r.matched;
        modified := !modified + r.modified;
        Option.iter (fun id -> upserted := Bson.doc [ ("index", Int i); ("_id", id) ] :: !upserted) r.upserted)
  in
  let made = match !upserted with [] -> [] | l -> [ ("upserted", Bson.Array (List.rev l)) ] in
  with_errors ([ ("n", Bson.Int (!matched + List.length !upserted)); ("nModified", Int !modified) ] @ made) errors

let delete ask =
  Args.without_let_and_collation ask.cmd;
  match existing ask (target ask) with
  | None -> values [ ("n", Int 0) ]
  | Some (e, c) ->
    let n = ref 0 in
    let errors =
      each ask (Args.list ask.cmd "deletes") (fun _ s -> n := !n + Engine.remove e ~multi:(Args.int s "limit" <> Some 1) c (Args.document s "q"))
    in
    with_errors [ ("n", Bson.Int !n) ] errors

let find_and_modify ask =
  Args.without_let_and_collation ask.cmd;
  let doc = Args.document ask.cmd and flag name = Args.flag ask.cmd name in
  let remove = flag "remove" and e, c = to_write ask in
  if remove && (flag "new" || flag "upsert" || Bson.get ask.cmd "update" <> None) then
    Refused.refuse 9 "Cannot specify both 'remove' and 'update', 'new' or 'upsert'";
  let projection = Projection.compile (doc "fields") in
  let before, after, r =
    Engine.find_and_modify e ~sort:(doc "sort") ~upsert:(flag "upsert") ?filters:(filters ask.cmd) c (doc "query")
      (if remove then `Remove else `Update (change ask.cmd "update"))
  in
  let value = Option.map (Projection.apply projection) (if flag "new" then after else before) in
  let n = if r.upserted <> None then 1 else r.matched in
  let updated = if remove then [] else [ ("updatedExisting", Bson.Bool (r.matched > 0)) ] in
  let made = match r.upserted with Some id -> [ ("upserted", id) ] | None -> [] in
  values
    [ ("lastErrorObject", Bson.doc ((("n", Bson.Int n) :: updated) @ made)); ("value", Option.value ~default:Bson.Null value) ]

(* ---- collections and indexes ---------------------------------------------------------------------------------------- *)

let selected ask docs =
  match Args.document ask.cmd "filter" with
  | Document [] -> docs
  | filter -> List.filter (Matcher.matches (Matcher.compile filter)) docs

let list_collections ask =
  let one e name =
    let options = match Engine.validator (Engine.collection e name) with Some v -> [ ("validator", v) ] | None -> [] in
    let known = [ ("name", Bson.str name); ("type", Bson.str "collection") ] in
    Bson.Document
      (if Args.flag ask.cmd "nameOnly" then known
       else known @ [ ("options", Document options); ("info", Bson.doc [ ("readOnly", Bool ask.server.read_only) ]); ("idIndex", id_index) ])
  in
  let docs = match engine_opt ask with None -> [] | Some e -> List.map (one e) (Engine.collection_names e) in
  results ask ~ns:(namespace ask "$cmd.listCollections") (selected ask docs)

let list_indexes ask =
  let name = target ask in
  let _, c = there ask name in
  results ask ~ns:(namespace ask name) (id_index :: List.map described (Engine.indexes c))

let list_databases ask =
  let may db = ask.who.user = None || List.exists (Role.allows ~write:false ~db) ask.who.roles in
  let one db =
    match Databases.find ask.server.databases db with
    | Some e when Engine.collection_names e <> [] ->
      let used = Int64.to_int (Engine.usage e).used_bytes in
      Some (used, Bson.doc [ ("name", String db); ("sizeOnDisk", Int used); ("empty", Bool false) ])
    | _ -> None
  in
  let all = List.filter_map one (List.filter may (Databases.names ask.server.databases)) in
  let total = List.fold_left (fun n (used, _) -> n + used) 0 all in
  values [ ("databases", Array (selected ask (List.map snd all))); ("totalSize", Int total); ("totalSizeMb", Int (total / 1_000_000)) ]

let create ask =
  let e, c = to_write ask in
  let without option = Refused.refuse 72 "Burrow does not have the option '%s'" option in
  if Args.flag ask.cmd "capped" then without "capped";
  List.iter (fun option -> if Bson.get ask.cmd option <> None then without option) [ "viewOn"; "timeseries"; "clusteredIndex" ];
  let validator = Args.document_opt ask.cmd "validator" in
  (match Engine.collection_opt e (Engine.name c) with
   | Some there when not (Option.equal Bson.same (Engine.validator there) validator) ->
     Refused.refuse 48 "Collection %s already exists." (namespace ask (Engine.name c))
   | Some _ -> ()
   | None -> Engine.create_collection e c ?validator ());
  []

let specs c = Engine.indexes c

let create_indexes ask =
  let e, c = to_write ask in
  let made = Engine.collection_opt e (Engine.name c) = None in
  let before = List.length (specs c) + 1 in
  let spec d = match Args.document d "key" with Document [ ("_id", _) ] -> None | _ -> Some (Key.of_description d) in
  (* all are looked at before the first is built *)
  let wanted = List.filter_map spec (Args.list ask.cmd "indexes") in
  List.iter (Engine.create_index e c) wanted;
  let after = List.length (specs c) + 1 in
  let note = if after = before then [ ("note", Bson.str "all indexes already exist") ] else [] in
  values ([ ("numIndexesBefore", Bson.Int before); ("numIndexesAfter", Int after); ("createdCollectionAutomatically", Bool made) ] @ note)

let drop_indexes ask =
  let e, c = there ask (target ask) in
  let was = List.length (specs c) + 1 in
  let drop name =
    if name = "_id_" then Refused.refuse 72 "cannot drop _id index";
    if not (List.mem name (Engine.index_names c)) then Refused.refuse 27 "index not found with name [%s]" name;
    Engine.drop_index e c ~name
  in
  let by_keys keys =
    match List.filter (fun (s : Key.spec) -> Bson.equal s.keys keys) (specs c) with
    | [] -> Refused.refuse 27 "can't find index with key: %s" (Bson.to_string keys)
    | found -> List.iter (fun (s : Key.spec) -> drop s.name) found
  in
  (match Bson.get ask.cmd "index" with
   | Some (String "*") -> List.iter drop (Engine.index_names c)
   | Some (String name) -> drop name
   | Some (Array names) -> List.iter (function Bson.String name -> drop name | v -> Args.wrong "index" v "string") names
   | Some (Document _ as keys) -> by_keys keys
   | Some v -> Args.wrong "index" v "string"
   | None -> Refused.refuse 40414 "BSON field 'dropIndexes.index' is missing but a required field");
  values [ ("nIndexesWas", Int was) ]

let coll_mod ask =
  let e, c = there ask (target ask) in
  Option.iter (fun v -> Engine.set_validator e c (match v with Bson.Document [] -> None | v -> Some v)) (Bson.get ask.cmd "validator");
  match Args.document_opt ask.cmd "index" with
  | None -> []
  | Some index ->
    let is (s : Key.spec) =
      match (Bson.get index "name", Bson.get index "keyPattern") with
      | Some (String name), _ -> s.name = name
      | _, Some keys -> Bson.equal s.keys keys
      | _ -> false
    in
    let seconds = match Bson.get_float index "expireAfterSeconds" with Some s -> s | None -> Refused.refuse 72 "only 'expireAfterSeconds' of an index can be changed" in
    (match List.find_opt is (specs c) with
     | None -> Refused.refuse 27 "cannot find that index of %s" (Engine.name c)
     | Some s ->
       let old = Bson.fields (described s) in
       let spec = Key.of_description (Document (List.remove_assoc "expireAfterSeconds" old @ [ ("expireAfterSeconds", Bson.Float seconds) ])) in
       Engine.drop_index e c ~name:s.name;
       Engine.create_index e c spec);
    []

let drop ask =
  let name = target ask in
  match existing ask name with
  | None -> values [ ("ns", String (namespace ask name)) ]
  | Some (e, c) ->
    let was = List.length (specs c) + 1 in
    Engine.drop_collection e name;
    values [ ("nIndexesWas", Int was); ("ns", String (namespace ask name)) ]

let drop_database ask =
  match engine_opt ask with
  | None -> []
  | Some e -> List.iter (Engine.drop_collection e) (Engine.collection_names e); values [ ("dropped", String ask.db) ]

let split_namespace ns =
  match String.index_opt ns '.' with
  | Some i -> (String.sub ns 0 i, String.sub ns (i + 1) (String.length ns - i - 1))
  | None -> Refused.refuse 73 "Invalid namespace: %s" ns

(* asked of admin, about any database *)
let rename ask =
  let db, name = split_namespace (target ask) and into_db, into = split_namespace (Args.text ask.cmd "to") in
  if db <> into_db then Refused.refuse 72 "Burrow renames within a database only";
  let e, _ = there { ask with db } name in
  Engine.rename_collection e ~replace:(Args.flag ask.cmd "dropTarget") name ~into;
  []

(* ---- for a replica ----------------------------------------------------------------------------------------------------- *)

let oplog ask =
  let e = engine ask in
  let from_lsn = Option.value ~default:0L (Args.int64 ask.cmd "fromLsn") and limit = Option.value ~default:1000 (Args.int ask.cmd "limit") in
  let rec fit used = function
    | [] -> []
    | entry :: rest ->
      let data = Codec.encode (Oplog.bson_of_entry entry) in
      let used' = used + String.length data in
      if used > 0 && used' > most_bytes then [] else data :: fit used' rest
  in
  [ ("entries", encoded (fit 0 (Engine.oplog_tail e ~from_lsn ~limit))); value "floor" (Int64 (Engine.oplog_floor e)); value "last" (Int64 (Engine.oplog_lsn e)) ]

(* ---- about the server ------------------------------------------------------------------------------------------------------- *)

let version = "7.0.0"
let started = Unix.gettimeofday ()
let largest = Bson.Int 16777216
let now () = Bson.Date (Int64.of_float (Unix.gettimeofday () *. 1000.))

let hello ask =
  values
    [ ("helloOk", Bool true); ("isWritablePrimary", Bool true); ("ismaster", Bool true); ("maxBsonObjectSize", largest);
      ("maxMessageSizeBytes", Int ask.server.max_message_bytes); ("maxWriteBatchSize", Int 100_000); ("localTime", now ());
      ("logicalSessionTimeoutMinutes", Int 30); ("connectionId", Int ask.who.connection); ("minWireVersion", Int 0); ("maxWireVersion", Int 21);
      ("readOnly", Bool ask.server.read_only) ]

let build_info _ =
  let numbers = List.map (fun n -> Bson.Int (int_of_string n)) (String.split_on_char '.' version) in
  values
    [ ("version", String version); ("versionArray", Array (numbers @ [ Bson.Int 0 ])); ("gitVersion", String "burrow"); ("modules", Array [ String "burrow" ]);
      ("bits", Int Sys.word_size); ("debug", Bool false); ("maxBsonObjectSize", largest); ("storageEngines", Array [ String "burrow" ]) ]

let counters = List.map (fun name -> (name, Atomic.make 0)) [ "insert"; "query"; "update"; "delete"; "getmore"; "command" ]

let counted = function "find" -> "query" | "getMore" -> "getmore" | ("insert" | "update" | "delete") as name -> name | _ -> "command"
let opcounters () = Bson.doc (List.map (fun (name, n) -> (name, Bson.Int (Atomic.get n))) counters)

let connection_status ask =
  let show = Args.flag ask.cmd "showPrivileges" in
  let users = match ask.who.user with Some u -> [ Bson.doc [ ("user", String u); ("db", String "admin") ] ] | None -> [] in
  let privilege role =
    let reads = [ "find"; "listCollections"; "listIndexes"; "collStats"; "dbStats"; "changeStream"; "killCursors" ] in
    let writes = [ "insert"; "update"; "remove"; "createCollection"; "createIndex"; "dropCollection"; "dropIndex"; "collMod"; "renameCollectionSameDB" ] in
    let db, actions = match (role : Role.t) with Root -> ("*", reads @ writes) | Read_write db -> (db, reads @ writes) | Read db -> (db, reads) in
    let db = if db = "*" then "" else db in
    Bson.doc [ ("resource", Bson.doc [ ("db", String db); ("collection", String "") ]); ("actions", Array (List.map Bson.str actions)) ]
  in
  let info =
    [ ("authenticatedUsers", Bson.Array users); ("authenticatedUserRoles", Array (List.map Role.bson ask.who.roles)) ]
    @ if show then [ ("authenticatedUserPrivileges", Bson.Array (List.map privilege ask.who.roles)) ] else []
  in
  values [ ("authInfo", Document info) ]

let server_status _ =
  let up = Unix.gettimeofday () -. started in
  values
    [ ("host", String (Unix.gethostname ())); ("version", String version); ("process", String "burrow"); ("pid", Int (Unix.getpid ())); ("uptime", Float (Float.round up));
      ("uptimeMillis", Int (int_of_float (up *. 1000.))); ("localTime", now ()); ("opcounters", opcounters ());
      ("storageEngine", Bson.doc [ ("name", String "burrow") ]) ]

let host_info _ =
  values
    [ ("system", Bson.doc [ ("currentTime", now ()); ("hostname", String (Unix.gethostname ())); ("numCores", Int (Domain.recommended_domain_count ())) ]);
      ("os", Bson.doc [ ("type", String Sys.os_type) ]) ]

let get_parameter ask =
  if Bson.get ask.cmd "featureCompatibilityVersion" <> None then values [ ("featureCompatibilityVersion", Bson.doc [ ("version", String "7.0") ]) ]
  else Refused.refuse 72 "no option found to get"

(* ---- all of them ------------------------------------------------------------------------------------------------------------- *)

type access = Anyone | Of_reader | Of_writer | Of_either of (ask -> [ `Read | `Write ])

let nothing_to_do _ = []

(* A command says here what it takes to use it, and one that is not here does not exist. *)
let commands =
  let all = Hashtbl.create 64 in
  List.iter
    (fun (names, access, f) -> List.iter (fun name -> Hashtbl.replace all name (access, f)) names)
    [ ([ "hello"; "isMaster"; "ismaster" ], Anyone, hello);
      ([ "ping"; "endSessions"; "refreshSessions"; "killSessions" ], Anyone, nothing_to_do);
      ([ "buildInfo"; "buildinfo" ], Anyone, build_info);
      ([ "whatsmyuri" ], Anyone, fun ask -> values [ ("you", String ask.who.peer) ]);
      ([ "connectionStatus" ], Anyone, connection_status);
      ([ "serverStatus" ], Anyone, server_status);
      ([ "hostInfo" ], Anyone, host_info);
      ([ "getParameter" ], Anyone, get_parameter);
      ([ "getLog" ], Anyone, fun _ -> values [ ("totalLinesWritten", Int 0); ("log", Array []) ]);
      ([ "getCmdLineOpts" ], Anyone, fun _ -> values [ ("argv", Array []); ("parsed", Document []) ]);
      ([ "listDatabases" ], Anyone, list_databases);
      ([ "getMore" ], Anyone, get_more);
      ([ "killCursors" ], Anyone, kill_cursors);
      ([ "find" ], Of_reader, find);
      ([ "count" ], Of_reader, count);
      ([ "distinct" ], Of_reader, distinct);
      ([ "aggregate" ], Of_either (fun ask -> if snd (Output.split (within ask (pipeline ask))) = None then `Read else `Write), aggregate);
      ([ "explain" ], Of_reader, explain);
      ([ "listCollections" ], Of_reader, list_collections);
      ([ "listIndexes" ], Of_reader, list_indexes);
      ([ "collStats"; "collstats" ], Of_reader, coll_stats);
      ([ "dbStats"; "dbstats" ], Of_reader, db_stats);
      ([ "burrowOplog" ], Of_reader, oplog);
      ([ "insert" ], Of_writer, insert);
      ([ "update" ], Of_writer, update);
      ([ "delete" ], Of_writer, delete);
      ([ "findAndModify"; "findandmodify" ], Of_writer, find_and_modify);
      ([ "create" ], Of_writer, create);
      ([ "createIndexes" ], Of_writer, create_indexes);
      ([ "dropIndexes"; "deleteIndexes" ], Of_writer, drop_indexes);
      ([ "collMod" ], Of_writer, coll_mod);
      ([ "drop" ], Of_writer, drop);
      ([ "dropDatabase" ], Of_writer, drop_database);
      ([ "renameCollection" ], Of_writer, rename) ];
  all

(* a rename is asked of admin, and is about where the collection is *)
let concerned ask = if ask.name = "renameCollection" then fst (split_namespace (target ask)) else ask.db

let run server who (cmd : Bson.t) =
  let name = match cmd with Document ((name, _) :: _) -> name | _ -> "" in
  match Hashtbl.find_opt commands name with
  | None -> Refused.refuse 59 "no such command: '%s'" name
  | Some (access, f) ->
    if Args.flag cmd "startTransaction" then
      Refused.refuse 20 "Burrow has transactions for the program it is in, not for its clients";
    let ask = { server; who; db = Args.text cmd "$db"; name; cmd } in
    let may ~write = if who.user <> None && not (List.exists (Role.allows ~write ~db:(concerned ask)) who.roles) then raise Denied in
    let writer () = may ~write:true; if server.read_only then Refused.refuse 13 "this endpoint is read only" in
    (match access with
     | Anyone -> ()
     | Of_reader -> may ~write:false
     | Of_writer -> writer ()
     | Of_either which -> ( match which ask with `Read -> may ~write:false | `Write -> writer ()));
    Atomic.incr (List.assoc (counted name) counters);
    f ask
