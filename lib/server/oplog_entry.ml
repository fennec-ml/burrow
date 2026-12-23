open Burrow
open Query

let v2 = ("v", Bson.Int 2)
let key (e : Oplog.entry) = Bson.doc [ ("_id", e.id) ]

(* ---- the catalog ------------------------------------------------------------------------------------------ *)

let on_id = ("idIndex", Bson.Document (v2 :: Bson.fields (Bson.Document (Key.description Key.id))))
let created name options = match Kind.of_options options with View _ | Series _ | Clustered _ -> [ ("create", name) ] @ Bson.fields options | Ordinary | Capped _ -> [ ("create", name) ] @ Bson.fields options @ [ on_id ]

let command ~db (e : Oplog.entry) what =
  let name = Bson.str e.ns and place name = Bson.str (db ^ "." ^ name) in
  match Bson.fields what with
  | ("create", options) :: _ -> created name options
  | ("drop", _) :: _ -> [ ("drop", name) ]
  | ("dropDatabase", _) :: _ -> [ ("dropDatabase", Int 1) ]
  | ("rename", String into) :: over ->
    [ ("renameCollection", place e.ns); ("to", place into); ("stayTemp", Bool false) ] @ List.map (fun (_, uuid) -> ("dropTarget", uuid)) over
  | ("cap", size) :: _ -> [ ("convertToCapped", name); ("size", size) ]
  | ("createIndexes", Array [ index ]) :: _ -> ("createIndexes", name) :: Bson.fields index
  | ("createIndexes", indexes) :: _ -> [ ("commitIndexBuild", name); ("indexes", indexes) ]
  | ("dropIndex", index) :: _ -> [ ("dropIndexes", name); ("index", Option.value ~default:Bson.Null (Bson.get index "name")) ]
  | ("modify", options) :: _ -> ("collMod", name) :: Bson.fields options
  | other -> other

(* ---- what was done ------------------------------------------------------------------------------------------ *)

let operation ~db (e : Oplog.entry) =
  let ui = if e.uuid = "" then [] else [ ("ui", Bson.Binary { subtype = 4; data = e.uuid }) ] in
  let is kind name o more = [ ("op", Bson.str kind); ("ns", Bson.str (db ^ "." ^ name)) ] @ ui @ (("o", o) :: more) in
  match e.what with
  | Inserted doc -> is "i" e.ns (Codec.decode doc) [ ("o2", key e) ]
  | Replaced doc -> is "u" e.ns (Codec.decode doc) [ ("o2", key e) ]
  | Changed delta -> is "u" e.ns (Bson.doc [ ("$v", Int 2); ("diff", delta) ]) [ ("o2", key e) ]
  | Deleted -> is "d" e.ns (key e) []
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
  let time = e.time - (of_ - 1 - e.index) and long n = Bson.Int64 (Int64.of_int n) in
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

let of_database ~db ~of_ entries =
  let rec documents_of (last : Oplog.entry option) operations bytes entries =
    let told = match last with Some e when operations <> [] -> [ entry ~of_ e (together e operations) ] | _ -> [] in
    match (entries : Oplog.entry list) with
    | [] -> told
    | ({ what = Command _; _ } as e) :: rest -> told @ (entry ~of_ e (operation ~db e) :: documents_of None [] 0 rest)
    | e :: rest ->
      let operation = operation ~db e in
      let bytes = bytes + if rest = [] && operations = [] then 0 else size operation in
      if bytes > most_bytes && operations <> [] then told @ documents_of (Some e) [ operation ] (size operation) rest
      else documents_of (Some e) (operation :: operations) bytes rest
  in
  documents_of None [] 0 entries

let documents ~db ~of_ entries =
  if db = "local" then List.filter_map (fun e -> Option.map (entry ~of_ e) (note e)) entries else of_database ~db ~of_ entries
