open Query

let ns_info = Fields.(make ~needed:[ "ns" ] [ ("ns", Text); Meant.field; ("encryptionInformation", Any) ])

let fields =
  Writing.shared
  @ Fields.[ ("ops", Each Object); ("nsInfo", Each (Part ns_info)); ("errorsOnly", Flag); ("let", Object); ("cursor", Part (make [ ("batchSize", Count) ])) ]

let insert_fields = Fields.(make ~needed:[ "insert"; "document" ] [ ("insert", Count); ("document", Object) ])

let update_fields =
  Fields.(make ~needed:[ "update"; "filter"; "updateMods" ]
    [ ("update", Count); ("filter", Object); ("updateMods", Any); ("constants", Object); ("arrayFilters", Each Object); ("multi", Flag); ("upsert", Flag);
      ("upsertSupplied", Flag); ("collation", Object); ("sort", Object); ("hint", Any) ])

let delete_fields = Fields.(make ~needed:[ "delete"; "filter" ] [ ("delete", Count); ("filter", Object); ("multi", Flag); ("collation", Object); ("hint", Any) ])

(* ---- where ---------------------------------------------------------------------------------------------- *)

let split ns =
  match String.index_opt ns '.' with
  | Some i when i > 0 && i < String.length ns - 1 -> (String.sub ns 0 i, String.sub ns (i + 1) (String.length ns - i - 1))
  | _ -> Refused.refuse 73 "Invalid namespace specified for bulkWrite: '%s'" ns

let infos (ask : Ask.t) = Fields.list ask.cmd "nsInfo"
let namespace info = split (Option.get (Fields.text info "ns"))
let namespaces ask = List.map namespace (infos ask)
let databases ask = List.sort_uniq String.compare (List.map fst (namespaces ask))

(* ---- what ------------------------------------------------------------------------------------------------- *)

type kind = Insert | Update | Delete

let statement (ask : Ask.t) places index op =
  let doc = Fields.object_ op and flag = Fields.flag op and hint = Bson.get op "hint" in
  let place () =
    let _, v = List.hd (Bson.fields op) in
    match Fields.whole v with
    | Some i when i < Array.length places -> places.(i)
    | _ -> Refused.refuse 2 "BulkWrite ops entry %s has an invalid nsInfo index." (Shown.value op)
  in
  let checked fields = Fields.check_all fields "bulkWrite.ops" op in
  match op with
  | Document (("insert", _) :: _) ->
    checked insert_fields;
    let into, _, meant = place () in
    (Insert, meant (Writing.insert ask into index (doc "document")))
  | Document (("update", _) :: _) ->
    checked update_fields;
    let into, vars, meant = place () in
    let u : Writing.change =
      { selector = doc "filter"; change = Writing.changes_of "Update" (Bson.get op "updateMods"); multi = flag "multi"; upsert = flag "upsert"; sort = doc "sort";
        filters = Fields.list op "arrayFilters"; hint; constants = doc "constants" }
    in
    (Update, meant (Writing.before_that (fun () -> Ask.collation op; Writing.check_change u) (Writing.update ask into ~vars index u)))
  | Document (("delete", _) :: _) ->
    checked delete_fields;
    let into, vars, meant = place () in
    let s = Writing.delete ask into ~vars index ~selector:(doc "filter") ~multi:(flag "multi") ~hint in
    (Delete, meant (Writing.before_that (fun () -> Ask.collation op; Hint.check hint) s))
  | Document ((name, _) :: _) -> Refused.refuse 40415 "BSON field 'bulkWrite.%s' is an unknown field." name
  | _ -> Refused.refuse 40415 "BSON field 'bulkWrite' is an unknown field."

(* ---- the answer --------------------------------------------------------------------------------------------- *)

let of_done kinds (index, (did : Writing.did)) =
  let modified = if kinds.(index) = Update then [ ("nModified", Bson.Int did.modified) ] else [] in
  let upserted = match did.upserted with Some id -> [ ("upserted", Bson.doc [ ("_id", id) ]) ] | None -> [] in
  (index, Bson.Document ([ ("ok", Bson.Float 1.); ("idx", Int index); ("n", Int did.n) ] @ modified @ upserted))

let of_error kinds (index, e) =
  let modified = if kinds.(index) = Update then [ ("nModified", Bson.Int 0) ] else [] in
  (index, Bson.Document ([ ("ok", Bson.Float 0.); ("idx", Int index) ] @ Answer.fields e @ [ ("n", Bson.Int 0) ] @ modified))

let run (ask : Ask.t) =
  let vars = Ask.vars ask ask.cmd in
  let place info =
    let db, name = namespace info in
    let there = { ask with db } in
    (Writing.into there (Ask.collection_name there (Some (String name))), vars, Writing.if_meant there name info)
  in
  let places = Array.of_list (List.map place (infos ask)) in
  let statements = List.mapi (statement ask places) (Writing.batch ask "ops") in
  let kinds = Array.of_list (List.map fst statements) in
  let outcome = Writing.run ask ~ordered:(Writing.is_ordered ask) (List.map snd statements) in
  let total kind f = List.fold_left (fun n (index, did) -> if kinds.(index) = kind then n + f did else n) 0 outcome.did in
  let did = if Fields.flag ask.cmd "errorsOnly" then [] else List.map (of_done kinds) outcome.did in
  let entries = List.sort (fun (a, _) (b, _) -> Int.compare a b) (did @ List.map (of_error kinds) outcome.errors) in
  let is_upsert (did : Writing.did) = did.upserted <> None in
  Batches.listed ask ~ns:(Ask.namespace ask "$cmd.bulkWrite") (List.map snd entries)
  @ Answer.values
      ([ ("nErrors", Bson.Int (List.length outcome.errors)); ("nInserted", Int (total Insert (fun did -> did.n)));
         ("nMatched", Int (total Update (fun did -> if is_upsert did then 0 else did.n))); ("nModified", Int (total Update (fun did -> did.modified)));
         ("nUpserted", Int (total Update (fun did -> if is_upsert did then 1 else 0))); ("nDeleted", Int (total Delete (fun did -> did.n))) ]
      @ Writing.again outcome)
