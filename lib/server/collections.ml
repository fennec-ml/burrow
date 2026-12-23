open Burrow
open Query

let refuse_options cmd = List.iter (fun name -> if Fields.there cmd name then Ask.refuse_option name)

(* ---- making and changing them --------------------------------------------------------------------------- *)

let validation_fields = Fields.[ ("validator", Object); ("validationLevel", Text); ("validationAction", Text) ]

let create_fields =
  validation_fields
  @ Fields.[ ("capped", Truth); ("size", Number); ("max", Number); ("viewOn", Text); ("pipeline", List); ("collation", Object); ("timeseries", Object);
             ("clusteredIndex", Any); ("expireAfterSeconds", Any); ("storageEngine", Object); ("indexOptionDefaults", Object); ("idIndex", Object);
             ("changeStreamPreAndPostImages", Object); ("encryptedFields", Object); ("flags", Number); ("temp", Truth) ]

let check_validation (ask : Ask.t) =
  let one name known =
    match Fields.text ask.cmd name with
    | Some v when not (List.mem v known) -> Refused.refuse 2 "Enumeration value '%s' for field '%s.%s' is not a valid value." v ask.name name
    | _ -> ()
  in
  one "validationLevel" [ "off"; "strict"; "moderate" ];
  one "validationAction" [ "error"; "warn"; "errorAndLog" ]

let without_images cmd =
  if Fields.flag (Fields.object_ cmd "changeStreamPreAndPostImages") "enabled" then Ask.refuse_option "changeStreamPreAndPostImages"

let to_make ask name =
  let name = Ask.to_write ask name in
  if String.starts_with ~prefix:"system." name then Refused.refuse 73 "Invalid system namespace: %s" (Ask.namespace ask name)

let has_these_options c cmd =
  let options v = Option.map Validation.options v in
  match Validation.of_options cmd with
  | wanted -> Option.equal Bson.same (options (Engine.validation c)) (options wanted)
  | exception Refused.Refused _ -> false

let create (ask : Ask.t) =
  let cmd = ask.cmd and name = Ask.collection ask in
  to_make ask name;
  let there = Fields.there cmd in
  if Fields.flag cmd "capped" then
    if not (there "size") then Refused.refuse 72 "the 'size' field is required when 'capped' is true" else Ask.refuse_option "capped";
  if there "size" || there "max" then
    Refused.refuse 72 "the 'capped' field needs to be true when either the 'size' or 'max' fields are present";
  if there "pipeline" && not (there "viewOn") then Refused.refuse 72 "'pipeline' requires 'viewOn' to also be specified";
  if there "temp" then Refused.refuse 72 "the 'temp' field is an invalid option";
  refuse_options cmd [ "viewOn"; "timeseries"; "clusteredIndex"; "expireAfterSeconds"; "encryptedFields" ];
  Ask.collation cmd;
  without_images cmd;
  check_validation ask;
  let e = Ask.engine ask in
  (match Engine.collection_opt e ?tx:(Ask.tx ask) name with
   | Some _ when ask.place <> None -> Refused.refuse 48 "Collection %s already exists." (Ask.namespace ask name)
   | Some there when has_these_options there cmd -> ()
   | Some _ -> Refused.refuse 48 "namespace '%s' already exists, but with different options" (Ask.namespace ask name)
   | None -> Engine.create_collection e ?tx:(Ask.tx ask) (Engine.collection e name) ?validation:(Validation.of_options cmd) ());
  []

(* what is not said stays, and all of it is written down *)
let changed_validation c cmd =
  let was = Option.fold ~none:(Bson.Document []) ~some:Validation.options (Engine.validation c) in
  let one (name, usual) =
    let given = if Fields.there cmd name then Bson.get cmd name else Bson.get was name in
    Option.map (fun v -> (name, v)) (if given = None then usual else given)
  in
  let options = List.filter_map one [ ("validator", None); ("validationLevel", Some (String "strict")); ("validationAction", Some (String "error")) ] in
  match Validation.of_options (Document options) with
  | v -> v
  | exception Refused.Refused (code, why) -> Refused.refuse code "Parsing of collection validator failed :: caused by :: %s" why

let change_fields =
  validation_fields
  @ Fields.[ ("index", Part Indexes.change_fields); ("viewOn", Text); ("pipeline", List); ("expireAfterSeconds", Any); ("cappedSize", Any); ("cappedMax", Any);
             ("timeseries", Object); ("changeStreamPreAndPostImages", Object); ("dryRun", Flag) ]

let change (ask : Ask.t) =
  let cmd = ask.cmd in
  let e, c = match Ask.existing ask (Ask.collection ask) with Some there -> there | None -> Refused.refuse 26 "ns does not exist" in
  refuse_options cmd [ "viewOn"; "pipeline"; "expireAfterSeconds"; "cappedSize"; "cappedMax"; "timeseries"; "dryRun" ];
  without_images cmd;
  check_validation ask;
  let index = Option.map (Indexes.change ask e c) (Fields.object_opt cmd "index") in
  if List.exists (fun (name, _) -> Fields.there cmd name) validation_fields then Engine.set_validation e c (changed_validation c cmd);
  Option.fold ~none:[] ~some:(fun change -> Answer.values (change ())) index

(* ---- their end, and other names -------------------------------------------------------------------------------- *)

let drop ask =
  let name = Ask.collection ask in
  match Ask.existing ask name with
  | None -> []
  | Some (e, c) ->
    let was = Indexes.number c in
    Engine.drop_collection e name;
    Answer.values [ ("nIndexesWas", Int was); ("ns", String (Ask.namespace ask name)) ]

let drop_database_fields = Fields.[ ("dropDatabase", Any) ]

let drop_database (ask : Ask.t) =
  if Option.bind (Bson.get ask.cmd ask.name) Fields.whole <> Some 1 then Refused.refuse 5255100 "Have to pass 1 as 'drop' parameter";
  if ask.db = "admin" then Refused.refuse 20 "Dropping the 'admin' database is prohibited.";
  Option.iter Engine.drop_all (Ask.engine_opt ask);
  []

let rename_fields = Fields.[ ("renameCollection", Text); ("to", Text); ("dropTarget", Not_null Flag); ("stayTemp", Flag) ]

let split what ns =
  match String.index_opt ns '.' with
  | Some i when i > 0 && i < String.length ns - 1 -> (String.sub ns 0 i, String.sub ns (i + 1) (String.length ns - i - 1))
  | _ -> Refused.refuse 73 "Invalid %s namespace: %s" what ns

let renamed (ask : Ask.t) = split "source" (Option.value ~default:"" (Fields.text ask.cmd ask.name))
let renamed_to (ask : Ask.t) = split "target" (Option.value ~default:"" (Fields.text ask.cmd "to"))

(* asked of admin, about any database *)
let rename (ask : Ask.t) =
  let db, name = renamed ask and into_db, into = renamed_to ask in
  if db <> into_db then Refused.refuse 72 "Burrow renames within a database only";
  if name = into then Refused.refuse 20 "Can't rename a collection to itself";
  let of_db = { ask with db } in
  to_make of_db (Ask.collection_name of_db (Some (String into)));
  match Ask.existing of_db name with
  | None -> Refused.refuse 26 "Source collection %s.%s does not exist" db name
  | Some (e, _) -> Engine.rename_collection e ~replace:(Fields.flag ask.cmd "dropTarget") name ~into; []

(* ---- what there is ------------------------------------------------------------------------------------------------ *)

let selected (ask : Ask.t) docs =
  match Fields.object_ ask.cmd "filter" with
  | Document [] -> docs
  | filter -> List.filter (Matcher.matches (Matcher.compile filter)) docs

let list_fields = Fields.[ ("filter", Object); ("nameOnly", Flag); ("authorizedCollections", Flag); ("cursor", Part (make [ ("batchSize", Count) ])) ]

let list (ask : Ask.t) =
  let one e name =
    let options = Option.fold ~none:(Bson.Document []) ~some:Validation.options (Engine.validation (Engine.collection e name)) in
    let known = [ ("name", Bson.str name); ("type", Bson.str "collection") ] in
    if Fields.flag ask.cmd "nameOnly" then Bson.Document known
    else
      Document
        (known @ [ ("options", options); ("info", Bson.doc [ ("readOnly", Bool ask.server.read_only) ]); ("idIndex", Indexes.of_id) ])
  in
  let may_see name = (not (Fields.flag ask.cmd "authorizedCollections")) || Need.is_met ask (Anything_on { db = ask.db; name }) in
  let docs = match Ask.engine_opt ask with None -> [] | Some e -> List.map (one e) (List.filter may_see (Engine.collection_names e)) in
  Batches.all ask ~ns:(Ask.namespace ask "$cmd.listCollections") (selected ask docs)

let databases_fields = Fields.[ ("filter", Object); ("nameOnly", Truth); ("authorizedDatabases", Flag) ]

let databases (ask : Ask.t) =
  let only_names = Fields.flag ask.cmd "nameOnly" in
  let all = Need.is_met ask (On_cluster "listDatabases") and of_who_asks = Fields.flag ~default:false ask.cmd "authorizedDatabases" in
  if Fields.there ask.cmd "authorizedDatabases" && not (of_who_asks || all) then Refused.refuse 13 "Insufficient permissions to list all databases";
  let may_see db = (all && not of_who_asks) || Need.is_met ask (Anything_in db) in
  let one db =
    match Databases.find ask.server.databases db with
    | Some e when Engine.collection_names e <> [] ->
      let used = (Engine.usage e).used_bytes in
      let size = if only_names then [] else [ ("sizeOnDisk", Bson.Int64 used); ("empty", Bool false) ] in
      Some (Int64.to_int used, Bson.Document (("name", Bson.str db) :: size))
    | _ -> None
  in
  let all = List.filter_map one (List.filter may_see (Databases.names ask.server.databases)) in
  let shown = selected ask (List.map snd all) in
  let total = List.fold_left (fun n (used, doc) -> if List.memq doc shown then n + used else n) 0 all in
  Answer.values
    (("databases", Bson.Array shown) :: if only_names then [] else [ ("totalSize", Bson.Int64 (Int64.of_int total)); ("totalSizeMb", Int64 (Int64.of_int (total / 1_000_000))) ])
