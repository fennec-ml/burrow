open Burrow
open Query

type about = Everything | Database | Collection of string
type full = As_logged | Looked_up | If_there | Required
type options = { full : full; before : full; expanded : bool; raw : bool; same_collection : bool }

let usual = { full = As_logged; before = As_logged; expanded = false; raw = false; same_collection = false }

type lack = { unknown : string list; why : string Lazy.t }
type t = { fields : Answer.t; ends : bool; lacks : lack option }

let v = Answer.value
let place db name = Bson.doc [ ("db", Bson.str db); ("coll", Bson.str name) ]
let uuid data = Bson.Binary { subtype = 4; data }

let id e ~ends = v "_id" (Resume_token.to_bson (Resume_token.of_entry e ~ends))

(* What all of them have. That of a transaction comes before the rest. *)
let event options (e : Oplog.entry) kind more : Answer.t =
  let session = match e.session with Some session -> Answer.values (Bson.fields session) | None -> [] in
  let of_collection = if options.expanded && e.uuid <> "" then [ v "collectionUUID" (uuid e.uuid) ] else [] in
  session
  @ [ id e ~ends:false; v "operationType" (String kind); v "clusterTime" (Clock.timestamp e.time) ]
  @ of_collection
  @ [ v "wallTime" (Date (Clock.milliseconds e.time)) ]
  @ more

let end_ (e : Oplog.entry) =
  let fields = [ id e ~ends:true; v "operationType" (String "invalidate"); v "clusterTime" (Clock.timestamp e.time) ] in
  { fields = fields @ [ v "wallTime" (Date (Clock.milliseconds e.time)) ]; ends = true; lacks = None }

(* ---- of documents --------------------------------------------------------------------------------------- *)

let not_kept what ~of_ ~db (e : Oplog.entry) kind =
  let event = Bson.doc [ ("operationType", String kind); ("ns", place db e.ns); ("clusterTime", Clock.timestamp e.time) ] in
  Printf.sprintf "Change stream was configured to require a %s for all %s events, but the %s was not found for event: %s" what of_ what (Message.closely event)

(* MongoDB looks for the document before the change, and then for the one after it. *)
let lacks options ~db (e : Oplog.entry) kind =
  match e.what with
  | Changed _ | Replaced _ | Deleted when options.before = Required && e.before = None ->
    let unknown = "fullDocumentBeforeChange" :: (if options.full = As_logged then [] else [ "fullDocument" ]) in
    Some { unknown; why = lazy (not_kept "pre-image" ~of_:"update, delete and replace" ~db e kind) }
  | Changed _ when options.full = Required && e.before = None ->
    Some { unknown = [ "fullDocument" ]; why = lazy (not_kept "post-image" ~of_:"update" ~db e kind) }
  | _ -> None

let document name = function Some doc -> [ (name, Codec.Raw doc) ] | None -> [ v name Null ]

let before options (e : Oplog.entry) =
  match options.before with As_logged | Looked_up -> [] | If_there | Required -> document "fullDocumentBeforeChange" e.before

(* as it is by now *)
let look_up options engine (e : Oplog.entry) =
  match Engine.collection_opt engine e.ns with
  | Some c when Engine.uuid c = e.uuid || not options.same_collection -> Engine.get engine c e.id
  | _ -> None

let after options engine (e : Oplog.entry) delta =
  let then_ () = Option.map (fun before -> Codec.encode (Delta.apply delta (Codec.decode before))) e.before in
  match options.full with
  | As_logged -> []
  | Looked_up -> document "fullDocument" (look_up options engine e)
  | If_there | Required -> document "fullDocument" (then_ ())

let described options delta =
  if options.raw then v "rawUpdateDescription" (Bson.doc [ ("$v", Int 2); ("diff", delta) ])
  else v "updateDescription" (Delta.describe ~expanded:options.expanded delta)

(* ---- of collections --------------------------------------------------------------------------------------- *)

let on_id given = ("idIndex", Bson.Document (Key.description Key.id @ Option.fold ~none:[] ~some:(fun c -> [ ("collation", c) ]) (Bson.get given "collation")))

(* Here MongoDB has these two before the key. *)
let index (spec : Bson.t) =
  let first, rest = List.partition (fun (name, _) -> name = "unique" || name = "hidden") (Bson.fields spec) in
  match rest with v :: rest -> Bson.Document (v :: (first @ rest)) | [] -> spec

let indexes = function Bson.Array specs -> ("indexes", Bson.Array (List.map index specs)) | spec -> ("indexes", Array [ index spec ])

(* In MongoDB a time series is a view, and that is what is told of it. *)
let as_a_view name (series : Kind.series) =
  let meta = Option.fold ~none:[] ~some:(fun meta -> [ ("metaField", Bson.String meta) ]) series.meta in
  let unpack = (("timeField", Bson.String series.time) :: meta) @ [ ("bucketMaxSpanSeconds", Bson.int (Kind.seconds series.span)) ] in
  [ ("viewOn", Bson.String ("system.buckets." ^ name)); ("pipeline", Array [ Bson.doc [ ("$_internalUnpackBucket", Bson.doc unpack) ] ]) ]

let made name given =
  match Kind.of_options given with
  | Series series -> (as_a_view name series, "timeseries")
  | View _ -> (Bson.fields given, "view")
  | Clustered _ -> (Bson.fields given, "collection")
  | Ordinary | Capped _ -> (Bson.fields given @ [ on_id given ], "collection")

(* Seconds that are changed are a long number, of whatever kind they were given. *)
let rec with_seconds fields =
  let field : string * Bson.t -> string * Bson.t = function
    | "expireAfterSeconds", ((Int _ | Float _) as v) -> ("expireAfterSeconds", Int64 (Int64.of_float (Option.get (Bson.as_float v))))
    | "index", Document index -> ("index", Document (with_seconds index))
    | field -> field
  in
  List.map field fields

(* Of a time series one hears only that its buckets are longer, for that is in the view. *)
let modified (e : Oplog.entry) given what =
  let was = Option.value ~default:(Bson.doc []) (Bson.get what "was") in
  match Kind.of_options was with
  | Series _ as kind -> (
    match (Kind.changed kind given, Bson.get given "timeseries") with Series series, Some _ -> Some (as_a_view e.ns series, []) | _ -> None)
  | View _ -> Some (Bson.fields given, [])
  | Ordinary | Capped _ | Clustered _ ->
    let index = Option.fold ~none:[] ~some:(fun was -> [ ("indexOptions", Bson.Document (with_seconds (Bson.fields was))) ]) (Bson.get what "indexWas") in
    let state = ("collectionOptions", Bson.Document (("uuid", uuid e.uuid) :: Bson.fields was)) :: index in
    Some (with_seconds (Bson.fields given), [ v "stateBeforeChange" (Bson.doc state) ])

(* ---- all of them --------------------------------------------------------------------------------------------- *)

let is_of_the_system name = String.starts_with ~prefix:"system." name

let of_command options ~about ~db (e : Oplog.entry) what =
  let event = event options e and ns = v "ns" (place db e.ns) in
  let one fields = [ { fields; ends = false; lacks = None } ] in
  let is name = about = Collection name in
  let ours = is e.ns || about = Database || about = Everything in
  let last fields = match about with Collection _ -> one fields @ [ end_ e ] | Database | Everything -> one fields in
  let expanded kind fields = if options.expanded && ours then one (event kind (ns :: fields)) else [] in
  let operation l = v "operationDescription" (Bson.doc l) in
  (* the new place is said first of all *)
  let renamed name more =
    let into = place db name in
    last (v "to" into :: event "rename" (ns :: (if options.expanded then [ operation (("to", into) :: more) ] else [])))
  in
  match Bson.fields what with
  | ("drop", _) :: _ -> if not ours || (e.uuid = "" && not options.expanded) then [] else last (event "drop" [ ns ])
  | ("rename", String name) :: _ ->
    if ours || is name then renamed name (Option.fold ~none:[] ~some:(fun uuid -> [ ("dropTarget", uuid) ]) (Bson.get what "over")) else []
  | ("dropDatabase", _) :: _ -> (
    let gone = one (event "dropDatabase" [ v "ns" (Bson.doc [ ("db", String db) ]) ]) in
    match about with Collection _ -> [] | Everything -> gone | Database -> gone @ [ end_ e ])
  | ("create", given) :: _ -> let described, kind = made e.ns given in expanded "create" [ operation described; v "nsType" (String kind) ]
  | ("createIndexes", specs) :: _ when e.uuid <> "" -> expanded "createIndexes" [ operation [ indexes specs ] ]
  | ("dropIndex", spec) :: _ when e.uuid <> "" -> expanded "dropIndexes" [ operation [ indexes spec ] ]
  | ("modify", given) :: _ -> (
    match modified e given what with Some (described, state) -> expanded "modify" (operation described :: state) | None -> [])
  | _ -> []

let of_entry options ~about ~db engine (e : Oplog.entry) =
  let ns = v "ns" (place db e.ns) and key = v "documentKey" (Bson.doc [ ("_id", e.id) ]) in
  let one kind fields = [ { fields = event options e kind fields; ends = false; lacks = lacks options ~db e kind } ] in
  let is_told = e.uuid <> "" && match about with Collection name -> name = e.ns | Everything | Database -> true in
  match e.what with
  | _ when is_of_the_system e.ns -> []
  | Command what -> of_command options ~about ~db e what
  | _ when not is_told -> []
  | Measured _ -> []
  | Inserted doc -> one "insert" [ ("fullDocument", Raw doc); ns; key ]
  | Replaced doc -> one "replace" (("fullDocument", Codec.Raw doc) :: ns :: key :: before options e)
  | Changed delta -> one "update" ((ns :: key :: described options delta :: before options e) @ after options engine e delta)
  | Deleted -> one "delete" (ns :: key :: before options e)
