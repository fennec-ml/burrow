open Burrow
open Query

let validation_fields = Fields.[ ("validator", Object); ("validationLevel", Text); ("validationAction", Text) ]
let images_fields = Fields.(make ~needed:[ "enabled" ] [ ("enabled", Flag) ])
let clustered_fields = Fields.(make ~needed:[ "key"; "unique" ] [ ("key", Object); ("unique", Flag); ("name", Text); ("v", Number) ])

let series_fields =
  Fields.(make ~needed:[ "timeField" ]
    [ ("timeField", Text); ("metaField", Text); ("granularity", Text); ("bucketMaxSpanSeconds", Number); ("bucketRoundingSeconds", Number) ])

let fields =
  validation_fields
  @ Fields.[ ("capped", Truth); ("size", Number); ("max", Number); ("viewOn", Text); ("pipeline", Each Object); ("collation", Object);
             ("timeseries", Part series_fields); ("clusteredIndex", Any); ("expireAfterSeconds", Number); ("storageEngine", Object);
             ("indexOptionDefaults", Part (make [ ("storageEngine", Object) ])); ("idIndex", Object); ("changeStreamPreAndPostImages", Part images_fields);
             ("encryptedFields", Object); ("flags", Number); ("temp", Truth) ]

(* ---- what documents have to be ------------------------------------------------------------------------ *)

let check_levels (ask : Ask.t) =
  let one name known =
    match Fields.text ask.cmd name with
    | Some v when not (List.mem v known) -> Refused.refuse 2 "Enumeration value '%s' for field '%s.%s' is not a valid value." v ask.name name
    | _ -> ()
  in
  one "validationLevel" [ "off"; "strict"; "moderate" ];
  one "validationAction" [ "error"; "warn"; "errorAndLog" ]

(* whether the documents are kept as they were before each change *)
let images = "changeStreamPreAndPostImages"
let has_images options = Fields.flag (Fields.object_ options images) "enabled"

let check_images (ask : Ask.t) =
  if Fields.there ask.cmd images && List.mem ask.db Change_options.internal then
    Refused.refuse 72 "%s collection option is not supported on the %s database" images ask.db

(* ---- the kinds ------------------------------------------------------------------------------------------ *)

let check_view (ask : Ask.t) ?collation name (view : Kind.view) =
  if String.contains view.on '$' then Refused.refuse 73 "invalid name for 'viewOn': %s" view.on;
  Engine.check_view (Ask.engine ask) ~shown:(Ask.namespace ask) ?collation name view

let not_with cmd what = List.iter (fun name -> if Fields.there cmd name then Refused.refuse 72 "%s" (what name))

let view cmd on =
  let there = Fields.there cmd in
  if there "idIndex" then Refused.refuse 72 "'idIndex' is not allowed with 'viewOn': %s" (Shown.value (Fields.object_ cmd "idIndex"));
  if there "clusteredIndex" then Refused.refuse 6026500 "The 'clusteredIndex' option is not supported with views";
  not_with cmd (Printf.sprintf "option not supported on a view: %s") [ images ];
  Kind.view ~on (Fields.list cmd "pipeline")

let clustered cmd (index : Bson.t) =
  match index with
  | Bool false -> Kind.ordinary
  | Document _ ->
    Fields.check_all clustered_fields "create.clusteredIndex" index;
    if Fields.there cmd "idIndex" then Refused.refuse 72 "The 'clusteredIndex' option is not supported with the 'idIndex' option";
    if not (Fields.flag index "unique") then Refused.refuse 5979700 "The clusteredIndex option requires unique: true to be specified";
    if not (Bson.equal (Fields.object_ index "key") (Bson.doc [ ("_id", Int 1) ])) then
      Refused.refuse 197 "The clusteredIndex option is only supported for key: {_id: 1}";
    let name = Fields.text index "name" in
    (match Fields.number index "v" with
     | None | Some 2 -> ()
     | Some v ->
       let shown = Bson.doc [ ("v", Bson.int v); ("key", Fields.object_ index "key"); ("name", String (Option.value ~default:"_id_" name)); ("unique", Bool true) ] in
       Refused.refuse 5979704 "Invalid clusteredIndex specification %s; cannot create a clusteredIndex with v=%d" (Shown.value shown) v);
    Kind.clustered ?name ?expire_after:(Fields.number cmd "expireAfterSeconds") ()
  | _ ->
    Refused.refuse 5979703
      "The 'clusteredIndex' legacy format {clusteredIndex: <bool>} is only supported for specific internal collections and vice versa"

let series ask name cmd how =
  let ns = Ask.namespace ask name in
  not_with cmd (Printf.sprintf "%s: 'timeseries' is not allowed with '%s'" ns)
    [ "capped"; "viewOn"; "validator"; "validationLevel"; "validationAction"; "clusteredIndex"; "idIndex"; images ];
  let number = Fields.number how in
  let span = Kind.span ?granularity:(Fields.text how "granularity") ?every:(number "bucketMaxSpanSeconds") ?rounding:(number "bucketRoundingSeconds") () in
  match Kind.series ?meta:(Fields.text how "metaField") ~span ?expire_after:(Fields.number cmd "expireAfterSeconds") (Option.get (Fields.text how "timeField")) with
  | kind -> kind
  | exception Refused.Refused (72, why) when String.ends_with ~suffix:"contain a '.'" why -> Refused.refuse 72 "%s: %s" ns why

let capped cmd =
  if not (Fields.there cmd "size") then begin
    if Fields.there cmd "clusteredIndex" then
      Refused.refuse 6127800 "Clustered capped collection only available with 'enableTestCommands' server parameter";
    Refused.refuse 72 "the 'size' field is required when 'capped' is true"
  end;
  let kind = Kind.capped ?most:(Fields.number cmd "max") (Option.get (Fields.number cmd "size")) in
  if Fields.there cmd "clusteredIndex" then
    Refused.refuse 6049200 "'size' field for capped collections is not allowed on clustered collections. Did you mean 'capped: true' with 'expireAfterSeconds'?";
  kind

(* What is said besides is looked at first, for MongoDB does so too. *)
let kind ask name cmd =
  let there = Fields.there cmd in
  if (there "size" || there "max") && not (Fields.flag cmd "capped") then
    Refused.refuse 72 "the 'capped' field needs to be true when either the 'size' or 'max' fields are present";
  if there "pipeline" && not (there "viewOn") then Refused.refuse 72 "'pipeline' requires 'viewOn' to also be specified";
  if there "temp" then Refused.refuse 72 "the 'temp' field is an invalid option";
  if there "expireAfterSeconds" && not (there "timeseries" || there "clusteredIndex") then
    Refused.refuse 72 "'expireAfterSeconds' is only supported on time-series collections or when the 'clusteredIndex' option is specified";
  match (Fields.object_opt cmd "timeseries", Fields.text cmd "viewOn", Bson.get cmd "clusteredIndex") with
  | Some how, _, _ -> series ask name cmd how
  | None, Some on, _ -> view cmd on
  | None, None, index -> (
    match (Fields.flag cmd "capped", index) with
    | true, _ -> capped cmd
    | false, (None | Some Null) -> Kind.ordinary
    | false, Some index -> clustered cmd index)

(* ---- its collation ------------------------------------------------------------------------------------------- *)

let collation cmd =
  let all = Option.bind (Fields.object_opt cmd "collation") Collation.of_collection in
  if not (Collation.same (Indexes.collation ~usual:all (Fields.object_ cmd "idIndex")) all) then
    Refused.refuse 2 "'idIndex' must have the same collation as the collection.";
  all

(* ---- all of it ---------------------------------------------------------------------------------------------- *)

let by_number stages = Bson.Document (List.mapi (fun i stage -> (string_of_int i, stage)) stages)

let refuse_another ask there ~wanted ~collation =
  let refuse why = Refused.refuse 48 "namespace '%s' already exists, but %s" (Ask.namespace ask (Engine.name there)) why in
  let shown c = Shown.value (Option.fold ~none:(Bson.Document []) ~some:Collation.to_bson c) and its = Engine.collation there in
  match (Engine.kind there, wanted) with
  | Kind.View _, Kind.View _ when not (Collation.same its collation) -> refuse (Printf.sprintf "with collation: %s rather than %s" (shown its) (shown collation))
  | View { on; _ }, View view when on <> view.on -> refuse (Printf.sprintf "is a view on %s rather than %s" (Ask.namespace ask on) (Ask.namespace ask view.on))
  | View { pipeline; _ }, View view ->
    refuse (Printf.sprintf "with pipeline %s rather than %s" (Shown.value (by_number pipeline)) (Shown.value (by_number view.pipeline)))
  | View _, _ -> refuse "is a view"
  | _, View _ -> refuse "is a collection rather than a view"
  | _ ->
    let uuid = ("uuid", Bson.Binary { subtype = 4; data = Engine.uuid there }) in
    refuse ("with different options: " ^ Shown.value (Bson.Document (uuid :: Bson.fields (Engine.options there))))

let not_in_a_transaction (ask : Ask.t) (kind : Kind.t) =
  if ask.place <> None then
    match kind with
    | View _ -> Refused.refuse 263 "Cannot create a view in a multi-document transaction."
    | Series _ -> Refused.refuse 263 "Cannot create a time-series collection in a multi-document transaction."
    | Ordinary | Capped _ | Clustered _ -> ()

let create (ask : Ask.t) =
  let cmd = ask.cmd and name = Ask.collection ask in
  if name <> "system.profile" then ignore (Ask.to_write ask name);
  let kind = kind ask name cmd and collation = collation cmd in
  if Fields.there cmd "encryptedFields" then Ask.refuse_option "encryptedFields";
  List.iter (fun d -> Indexes.check_storage (Fields.object_ d "storageEngine")) [ cmd; Fields.object_ cmd "indexOptionDefaults" ];
  Option.iter (Indexes.check_on_id cmd ~usual:collation) (Fields.object_opt cmd "idIndex");
  check_images ask;
  check_levels ask;
  let has_images = has_images cmd and validation () = match kind with View _ -> None | _ -> Validation.of_options cmd in
  let storage = match (kind, Fields.object_ cmd "storageEngine") with View _, _ | _, Document [] -> None | _, engine -> Some engine in
  let has_these_options there =
    match validation () with rule -> Engine.is_made_with there ?collation ?storage ~images:has_images rule kind | exception Refused.Refused _ -> false
  in
  let e = Ask.engine ask and tx = Ask.tx ask in
  not_in_a_transaction ask kind;
  (* no client can say one, but {!Applying} does *)
  let uuid = match Bson.get cmd "uuid" with Some (Binary { data; _ }) when String.length data = 16 -> Some data | _ -> None in
  (match (Engine.collection_opt e ?tx name, kind) with
   | Some _, _ when ask.place <> None -> Refused.refuse 48 "Collection %s already exists." (Ask.namespace ask name)
   | Some there, _ -> if not (has_these_options there) then refuse_another ask there ~wanted:kind ~collation
   | None, View view -> check_view ask ?collation name view; Engine.create_collection e (Engine.collection e name) ?collation ~kind ()
   | None, _ -> Engine.create_collection e ?tx ?uuid (Engine.collection e name) ?collation ?storage ?validation:(validation ()) ~images:has_images ~kind ());
  []

let copy e ~tx c ?(kind = Engine.kind c) name =
  let copy = Engine.collection e name in
  Engine.create_collection e ~tx copy ?collation:(Engine.collation c) ?storage:(Engine.storage c) ?validation:(Engine.validation c)
    ~images:(Engine.has_images c) ~kind ();
  copy
