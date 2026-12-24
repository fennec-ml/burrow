open Burrow
open Query

(* ---- their end, and other names -------------------------------------------------------------------------------- *)

let drop ask =
  let name = Ask.collection ask in
  if List.mem name [ "system.users"; "system.roles"; "system.version"; "system.replset"; "system.backup_users" ] then
    Refused.refuse 20 "cannot drop system collection %s" (Ask.namespace ask name);
  if name = Kind.profile && (Profiles.of_ ask.server.profiles ask.db).level > 0 then
    Refused.refuse 20 "turn off profiling before dropping system.profile collection";
  Heed.while_used ask [ name ];
  match Ask.existing ask name with
  | None when List.mem name (Derived.names ask) ->
    Derived.drop ask name;
    Answer.values [ ("nIndexesWas", Bson.Int 1); ("ns", String (Ask.namespace ask name)) ]
  | None -> []
  | Some (e, c) ->
    let was = if Engine.is_view c then [] else [ ("nIndexesWas", Bson.Int (Engine.number_of_indexes c)) ] in
    Index_uses.gone ask.server.uses ~collection:(Engine.uuid c);
    Engine.drop_collection e name;
    Answer.values (was @ [ ("ns", String (Ask.namespace ask name)) ])

let drop_database_fields = Fields.[ ("dropDatabase", Any) ]

let drop_database (ask : Ask.t) =
  if Option.bind (Bson.get ask.cmd ask.name) Fields.whole <> Some 1 then Refused.refuse 5255100 "Have to pass 1 as 'drop' parameter";
  if ask.db = "admin" then Refused.refuse 20 "Dropping the 'admin' database is prohibited.";
  Option.iter (fun e -> Heed.while_used ask (Engine.collection_names e)) (Ask.engine_opt ask);
  let drop e =
    List.iter (fun name -> Index_uses.gone ask.server.uses ~collection:(Engine.uuid (Engine.collection e name))) (Engine.collection_names e);
    Engine.drop_all e;
    Server.dropped ask.server ask.db e
  in
  Option.iter drop (Ask.engine_opt ask);
  Profiles.over ask.server.profiles ask.db;
  []

let rename_fields = Fields.[ ("renameCollection", Text); ("to", Text); ("dropTarget", Not_null Flag); ("stayTemp", Flag); Meant.field ]

let split what ns =
  let invalid ns = Refused.refuse 73 "Invalid %s namespace: %s" what ns in
  match String.index_opt ns '.' with
  | None | Some 0 -> invalid ns
  | Some i -> (
    match (String.sub ns 0 i, String.sub ns (i + 1) (String.length ns - i - 1)) with
    | db, "" -> invalid db
    | _, name when name.[0] = '.' -> Refused.refuse 73 "Collection names cannot start with '.': %s" name
    | place -> place)

let renamed (ask : Ask.t) = split "source" (Option.value ~default:"" (Fields.text ask.cmd ask.name))
let renamed_to (ask : Ask.t) = split "target" (Option.value ~default:"" (Fields.text ask.cmd "to"))

(* asked of admin, about any database *)
let rename (ask : Ask.t) =
  let db, name = renamed ask and into_db, into = renamed_to ask in
  let here = { ask with db } and there = { ask with db = into_db } in
  if db = into_db && name = into then Refused.refuse 20 "Can't rename a collection to itself";
  if List.mem "system.js" [ name; into ] then Refused.refuse 20 "renaming system.js collection or renaming to system.js is not allowed";
  if db <> into_db && Fields.there ask.cmd Meant.name then Refused.refuse 72 "Cannot provide an expected collection UUID when renaming across databases";
  if not (Databases.valid_name into_db) then Refused.refuse 73 "Invalid target namespace: %s.%s" into_db into;
  let check what (ask : Ask.t) name =
    try ignore (Ask.to_write ask (Ask.collection_name ask (Some (String name)))) with
    | Refused.Refused (73, why) -> Refused.refuse 20 "error with %s namespace: %s" what why
  in
  check "source" here name;
  check "target" there into;
  Meant.check here name ask.cmd;
  Heed.while_used here [ name ];
  Heed.while_used there [ into ];
  let is_view (_, c) = Engine.is_view c and replace = Fields.flag ask.cmd "dropTarget" in
  match Ask.existing here name with
  | None when db = into_db -> Refused.refuse 26 "Source collection %s.%s does not exist" db name
  | None -> Refused.refuse 26 "source namespace does not exist"
  | Some (_, c) when match Engine.kind c with View _ | Series _ -> true | Ordinary | Capped _ | Clustered _ -> false ->
    Refused.refuse 166 "cannot rename view: %s.%s" db name
  | Some _ when Option.fold ~none:false ~some:is_view (Ask.existing there into) -> Refused.refuse 48 "a view already exists with that name: %s.%s" into_db into
  | Some (e, _) when db = into_db -> Engine.rename_collection e ~replace name ~into; []
  | Some (e, c) -> Moving.move ask e c ~into:(there, into) ~replace; []

(* ---- what there is ------------------------------------------------------------------------------------------------ *)

let selected (ask : Ask.t) docs =
  match Fields.object_ ask.cmd "filter" with
  | Document [] -> docs
  | filter -> List.filter (Matcher.matches (Matcher.compile filter)) docs

let list_fields = Fields.[ ("filter", Object); ("nameOnly", Flag); ("authorizedCollections", Flag); ("cursor", Part (make [ ("batchSize", Count) ])) ]

let compare_names (a, _, _) (b, _, _) = String.compare a b
let type_of (c : Engine.collection) = match Engine.kind c with View _ -> "view" | Series _ -> "timeseries" | Ordinary | Capped _ | Clustered _ -> "collection"

let described (ask : Ask.t) c =
  let info = [ ("readOnly", Bson.Bool (ask.server.read_only || Engine.is_view c)) ] in
  let uuid = match Engine.kind c with View _ | Series _ -> [] | _ -> [ ("uuid", Bson.Binary { subtype = 4; data = Engine.uuid c }) ] in
  let on_id = match Engine.kind c with Ordinary | Capped _ -> List.map (fun index -> ("idIndex", index)) (Indexes.on_id c) | View _ | Clustered _ | Series _ -> [] in
  [ ("options", Engine.options c); ("info", Bson.Document (info @ uuid)) ] @ on_id

let list (ask : Ask.t) =
  let one (name, type_, more) = Bson.Document ([ ("name", Bson.str name); ("type", Bson.str type_) ] @ if Fields.flag ask.cmd "nameOnly" then [] else more ()) in
  let may_see (name, _, _) = (not (Fields.flag ask.cmd "authorizedCollections")) || Need.is_met ask (Anything_on { db = ask.db; name }) in
  let of_engine e = List.map (fun name -> let c = Engine.collection e name in (name, type_of c, fun () -> described ask c)) (Engine.collection_names e) in
  let derived = List.map (fun name -> (name, "collection", fun () -> Derived.described ask name)) (Derived.names ask) in
  let all = List.sort compare_names (Option.fold ~none:[] ~some:of_engine (Ask.engine_opt ask) @ derived) in
  Batches.listed ask ~ns:(Ask.namespace ask "$cmd.listCollections") (selected ask (List.map one (List.filter may_see all)))

let databases_fields = Fields.[ ("filter", Object); ("nameOnly", Truth); ("authorizedDatabases", Flag) ]

let databases (ask : Ask.t) =
  let only_names = Fields.flag ask.cmd "nameOnly" in
  let all = Need.is_met ask (On_cluster "listDatabases") and of_who_asks = Fields.flag ~default:false ask.cmd "authorizedDatabases" in
  if Fields.there ask.cmd "authorizedDatabases" && not (of_who_asks || all) then Refused.refuse 13 "Insufficient permissions to list all databases";
  let may_see db = (all && not of_who_asks) || Need.is_met ask (Anything_in db) in
  let one db =
    let taking used =
      let size = if only_names then [] else [ ("sizeOnDisk", Bson.Int64 used); ("empty", Bool false) ] in
      Some (Int64.to_int used, Bson.Document (("name", Bson.str db) :: size))
    in
    match Databases.find ask.server.databases db with
    | Some e when Engine.collection_names e <> [] -> taking (Engine.usage e).used_bytes
    | _ -> None
    | exception Refused.Refused _ -> taking 0L (* it cannot be opened, but it is there *)
  in
  let all = List.filter_map one (List.filter may_see (Databases.names ask.server.databases)) in
  let shown = selected ask (List.map snd all) in
  let total = List.fold_left (fun n (used, doc) -> if List.memq doc shown then n + used else n) 0 all in
  let long n = Bson.Int64 (Int64.of_int n) in
  Answer.values (("databases", Bson.Array shown) :: if only_names then [] else [ ("totalSize", long total); ("totalSizeMb", long (total / 1_000_000)) ])
