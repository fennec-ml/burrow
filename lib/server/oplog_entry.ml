open Burrow
open Query

let key (e : Oplog.entry) = Bson.doc [ ("_id", e.id) ]

(* ---- the catalog ------------------------------------------------------------------------------------------ *)

let on_id = ("idIndex", Bson.Document (Key.description Key.id))

let created name options =
  let on_id = match Kind.of_options options with View _ | Series _ | Clustered _ -> [] | Ordinary | Capped _ -> [ on_id ] in
  (("create", name) :: Bson.fields options) @ on_id

let command ~db (e : Oplog.entry) what =
  let name = Bson.str e.ns and place name = Bson.str (db ^ "." ^ name) in
  match Bson.fields what with
  | ("create", options) :: _ -> created name options
  | ("drop", _) :: _ -> [ ("drop", name) ]
  | ("dropDatabase", _) :: _ -> [ ("dropDatabase", Int 1) ]
  | ("rename", String into) :: more -> (
    match List.assoc_opt "filled" more with
    | Some size -> [ ("convertToCapped", Bson.str into); ("size", size) ]
    | None ->
      let over = Option.fold ~none:[] ~some:(fun uuid -> [ ("dropTarget", uuid) ]) (List.assoc_opt "over" more) in
      [ ("renameCollection", place e.ns); ("to", place into); ("stayTemp", Bool false) ] @ over)
  | ("createIndexes", Array [ index ]) :: _ -> ("createIndexes", name) :: Bson.fields index
  | ("createIndexes", indexes) :: _ -> [ ("commitIndexBuild", name); ("indexes", indexes) ]
  | ("dropIndex", index) :: _ -> [ ("dropIndexes", name); ("index", Option.value ~default:Bson.Null (Bson.get index "name")) ]
  | ("modify", options) :: _ -> ("collMod", name) :: Bson.fields options
  | other -> other

(* ---- what was done ------------------------------------------------------------------------------------------ *)

let operation ~db (e : Oplog.entry) =
  let ui = if e.uuid = "" then [] else [ ("ui", Bson.Binary { subtype = 4; data = e.uuid }) ] in
  let is kind name o more = [ ("op", Bson.str kind); ("ns", Bson.str (db ^ "." ^ name)) ] @ ui @ (("o", o) :: more) in
  (* documents without a collection that can be told of are the buckets of a time series *)
  let where = if e.uuid = "" then "system.buckets." ^ e.ns else e.ns in
  let changed diff = is "u" where (Bson.doc [ ("$v", Int 2); ("diff", diff) ]) [ ("o2", key e) ] in
  match e.what with
  | Inserted doc -> is "i" where (Codec.decode doc) [ ("o2", key e) ]
  | Replaced doc -> is "u" where (Codec.decode doc) [ ("o2", key e) ]
  | Changed delta -> changed delta
  | Measured rows -> changed (Bson.doc [ ("i", Codec.decode rows) ])
  | Deleted -> is "d" where (key e) []
  | Command what -> is "c" "$cmd" (Document (command ~db e what)) []

(* What a member has for itself is not told, but that the set has begun, or is another by now. *)
let note (e : Oplog.entry) =
  let note message = Some [ ("op", Bson.str "n"); ("ns", Bson.str ""); ("o", Bson.doc [ ("msg", Bson.str message) ]) ] in
  match e.what with
  | Inserted _ when e.ns = "system.replset" -> note "initiating set"
  | Replaced _ | Changed _ when e.ns = "system.replset" -> note "Reconfig set"
  | _ -> None

(* as an entry, with what each of them has *)
let entry ~of_ (e : Oplog.entry) operation =
  let time = e.time - (of_ - 1 - Oplog.nth e) and long n = Bson.Int64 (Int64.of_int n) in
  Bson.Document
    (operation @ [ ("ts", Clock.timestamp time); ("t", long Replica_set.term); ("v", long 2); ("wall", Date (Clock.milliseconds time)) ])

(* What a client has done in a transaction is always written so, even if it is but one thing. *)
let together (e : Oplog.entry) operations =
  match (operations, e.session) with
  | [ only ], None -> only
  | several, session ->
    let all = Bson.doc [ ("applyOps", Array (List.rev_map (fun fields -> Bson.Document fields) several)) ] in
    Option.fold ~none:[] ~some:Bson.fields session @ [ ("op", Bson.str "c"); ("ns", Bson.str "admin.$cmd"); ("o", all) ]

(* ---- a transaction --------------------------------------------------------------------------------------------- *)

let most_bytes = 16 * 1024 * 1024
let size operation = String.length (Codec.encode (Document operation))

let of_databases ~of_ entries =
  let rec documents_of (last : Oplog.entry option) operations bytes entries =
    let told = match last with Some e when operations <> [] -> [ entry ~of_ e (together e operations) ] | _ -> [] in
    match (entries : (string * Oplog.entry) list) with
    | [] -> told
    | (db, ({ what = Command _; session = None; _ } as e)) :: rest -> told @ (entry ~of_ e (operation ~db e) :: documents_of None [] 0 rest)
    | (db, e) :: rest ->
      let operation = operation ~db e in
      let bytes = bytes + if rest = [] && operations = [] then 0 else size operation in
      if bytes > most_bytes && operations <> [] then told @ documents_of (Some e) [ operation ] (size operation) rest
      else documents_of (Some e) (operation :: operations) bytes rest
  in
  documents_of None [] 0 entries

(* The log does not have the documents of a collection that is capped, so nobody hears of the other one that it is until then. *)
let is_told (e : Oplog.entry) =
  match e.what with
  | Command what -> ( match Bson.get what "create" with Some options -> not (Bson.get options "temp" <> None && Bson.get options "capped" <> None) | None -> true)
  | _ -> true

let documents ~of_ entries =
  match entries with
  | ("local", _) :: _ -> List.filter_map (fun (_, e) -> Option.map (entry ~of_ e) (note e)) entries
  | _ -> of_databases ~of_ (List.filter (fun (_, e) -> is_told e) entries)
