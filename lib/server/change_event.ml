open Burrow
open Query

type about = Everything | Database | Collection of string
type full = As_logged | Looked_up | If_there | Required
type options = { full : full; before : full; expanded : bool }

let fields =
  Fields.[ ("fullDocument", Text); ("fullDocumentBeforeChange", Text); ("showExpandedEvents", Any); ("showSystemEvents", Any); ("showMigrationEvents", Any);
           ("showRawUpdateDescription", Any) ]

let flag spec name =
  match Bson.get spec name with
  | None -> false
  | Some (Bool b) -> b
  | Some v -> Refused.refuse 14 "Field '%s' should be a boolean value, but found: %s" name (Schema.type_name v)

let options spec =
  let choice name known =
    match Fields.text spec name with
    | None -> As_logged
    | Some value -> (
      match List.assoc_opt value known with
      | Some choice -> choice
      | None -> Refused.refuse 2 "Enumeration value '%s' for field '$changeStream.%s' is not a valid value." value name)
  in
  let kept = [ ("whenAvailable", If_there); ("required", Required) ] in
  { full = choice "fullDocument" (("default", As_logged) :: ("updateLookup", Looked_up) :: kept);
    before = choice "fullDocumentBeforeChange" (("off", As_logged) :: kept);
    expanded = flag spec "showExpandedEvents" }

type t = { fields : Answer.t; ends : bool }

let place db name = Bson.doc [ ("db", Bson.str db); ("coll", Bson.str name) ]

(* The log has a document when it is new, and what has changed in it. *)
let not_kept what ~of_ ~db (e : Oplog.entry) kind =
  let t, i = e.time in
  let event = Bson.doc [ ("operationType", String kind); ("ns", place db e.ns); ("clusterTime", Timestamp { t; i }) ] in
  Refused.refuse 47 "Change stream was configured to require a %s for all %s events, but the %s was not found for event: %s" what of_ what (Shown.value event)

let of_entry options ~about ~db ~find (e : Oplog.entry) =
  let v name v = [ (name, Codec.Value v) ] in
  let t, i = e.time in
  let event ?(first = []) ?(document = []) ?(ns = v "ns" (place db e.ns)) kind more =
    first
    @ v "operationType" (Bson.String kind)
    @ v "clusterTime" (Timestamp { t; i })
    @ v "wallTime" (Date (Int64.of_float (Float.round (e.wall *. 1000.))))
    @ document @ ns @ more
  in
  let one fields = [ { fields; ends = false } ] in
  let last fields = [ { fields; ends = false }; { fields = event ~ns:[] "invalidate" []; ends = true } ] in
  let expanded what fields = if options.expanded then one (event what fields) else [] in
  let described l = v "operationDescription" (Bson.doc l) in
  let key = v "documentKey" (Bson.doc [ ("_id", e.id) ]) in
  let before kind =
    match options.before with
    | As_logged | Looked_up -> []
    | If_there -> v "fullDocumentBeforeChange" Null
    | Required -> not_kept "pre-image" ~of_:"update, delete and replace" ~db e kind
  in
  let after () =
    let there = function Some doc -> [ ("fullDocument", Codec.Raw doc) ] | None -> v "fullDocument" Null in
    match options.full with
    | As_logged -> []
    | Looked_up -> there (find e.ns e.id)
    | If_there -> there None
    | Required -> not_kept "post-image" ~of_:"update" ~db e "update"
  in
  let ours = match about with Collection name -> name = e.ns | Everything | Database -> true in
  let gone fields = match about with Collection _ -> last fields | Everything | Database -> one fields in
  match (e.op, e.what) with
  | Insert, Document doc -> one (event "insert" ~document:[ ("fullDocument", Raw doc) ] key)
  | Update, Document doc -> one (event "replace" ~document:[ ("fullDocument", Raw doc) ] (key @ before "replace"))
  | Update, Changed delta ->
    one (event "update" (key @ v "updateDescription" (Delta.describe ~expanded:options.expanded delta) @ after () @ before "update"))
  | Delete, _ -> one (event "delete" (key @ before "delete"))
  | Command, Document doc -> (
    match Codec.decode doc with
    | Document [ ("drop", _) ] when ours -> gone (event "drop" [])
    | Document [ (("rename" | "renameOver"), String name) ] when ours || about = Collection name ->
      let into = place db name in
      gone (event ~first:(v "to" into) "rename" (if options.expanded then described [ ("to", into) ] else []))
    | Document [ ("dropDatabase", _) ] when ours -> (if about = Database then last else one) (event "dropDatabase" ~ns:(v "ns" (Bson.doc [ ("db", String db) ])) [])
    | Document [ ("create", given) ] when ours ->
      let is name = Bson.get given name <> None in
      let of_id = Bson.doc [ ("v", Int 2); ("key", Bson.doc [ ("_id", Int 1) ]); ("name", String "_id_") ] in
      let of_id = if is "viewOn" || is "clusteredIndex" || is "timeseries" then [] else [ ("idIndex", of_id) ] in
      let kind = if is "viewOn" then "view" else if is "timeseries" then "timeseries" else "collection" in
      expanded "create" (described (Bson.fields given @ of_id) @ v "nsType" (String kind))
    | Document [ ("createIndex", spec) ] when ours -> expanded "createIndexes" (described [ ("indexes", Array [ spec ]) ])
    | Document [ ("dropIndex", spec) ] when ours -> expanded "dropIndexes" (described [ ("indexes", Array [ spec ]) ])
    | Document (("modify", given) :: ("was", was) :: more) when ours ->
      let of_index = match more with [ ("index", was) ] -> [ ("indexOptions", was) ] | _ -> [] in
      let before = if Bson.get was "viewOn" = None then v "stateBeforeChange" (Bson.doc (("collectionOptions", was) :: of_index)) else [] in
      expanded "modify" (described (Bson.fields given) @ before)
    | Document [ ("cap", _) ] when ours ->
      let into = place db e.ns in
      let from = v "ns" (place db ("tmp.convertToCapped." ^ e.ns)) in
      gone (event ~first:(v "to" into) ~ns:from "rename" (if options.expanded then described [ ("to", into) ] else []))
    | _ -> [])
  | _ -> []
