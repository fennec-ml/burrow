open Burrow
open Query

let shown spec = Bson.Document (Key.description spec)

let on_id c =
  match (Engine.on_id c, Engine.kind c) with
  | None, _ -> []
  (* in a clustered collection the documents themselves are the first one *)
  | Some spec, Clustered _ ->
    let first, collation = List.partition (fun (name, _) -> name <> "collation") (Key.description spec) in
    [ Bson.Document (first @ [ ("unique", Bson.Bool true) ] @ collation @ [ ("clustered", Bson.Bool true) ]) ]
  | Some spec, _ -> [ shown spec ]

let described c = on_id c @ List.map shown (Engine.indexes ~unfinished:true c)
let all c = Option.to_list (Engine.on_id c) @ Engine.indexes ~unfinished:true c
let unfinished c = let ready = Engine.index_names c in List.filter (fun name -> not (List.mem name ready)) (Engine.index_names ~unfinished:true c)

(* ---- making them -------------------------------------------------------------------------------------- *)

(* [ns], [dropDups] and [bucketSize] mean nothing any more, and what is said to WiredTiger means nothing to Burrow *)
let known =
  [ "key"; "name"; "unique"; "sparse"; "partialFilterExpression"; "expireAfterSeconds"; "v"; "ns"; "background"; "dropDups"; "collation"; "hidden"; "clustered";
    "prepareUnique"; "storageEngine"; "bucketSize" ]
  @ Key.option_names

let check_known d =
  let one (name, _) =
    if not (List.mem name known) then Refused.refuse 197 "The field '%s' is not valid for an index specification. Specification: %s" name (Message.value d)
  in
  List.iter one (Bson.fields d)

let check_name = function
  | None -> Refused.refuse 9 "The 'name' field is a required property of an index specification"
  | Some (Bson.String "*") -> Refused.refuse 2 "The index name '*' is not valid."
  | Some (String "") -> Refused.refuse 67 "index name cannot be empty"
  | Some (String _) -> ()
  | Some v -> Refused.refuse 14 "The field 'name' must be a string, but got %s" (Schema.type_name v)

let must_be_object name = function
  | Some (Bson.Document _) -> ()
  | Some v -> Refused.refuse 14 "The field '%s' must be an object, but got %s" name (Schema.type_name v)
  | None -> Refused.refuse 9 "The '%s' field is a required property of an index specification" name

let check_flag d name =
  match Bson.get d name with
  | None | Some (Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _) -> ()
  | Some v -> Refused.refuse 14 "The field '%s has value %s: %s, which is not convertible to bool" name name (Message.value v)

let check_number d name =
  match Bson.get d name with
  | Some v when Bson.as_float v = None -> Refused.refuse 14 "The field '%s' must be a number, but got %s" name (Schema.type_name v)
  | _ -> ()

let check_text d name =
  match Bson.get d name with
  | None | Some (String _) -> ()
  | Some v -> Refused.refuse 14 "The field '%s' must be a string, but got %s" name (Schema.type_name v)

let check_version d =
  match Bson.get d "v" with
  | None -> ()
  | Some v -> (
    match Num.to_int32 v with
    | Some 1 when Fields.there d "collation" ->
      Refused.refuse 67 "Invalid index specification %s; cannot create an index with the 'collation' option and v=1" (Message.value d)
    | Some (1 | 2) -> ()
    | None -> Refused.refuse 2 "Index version must be representable as a 32-bit integer, but got %s" (Message.value v)
    | _ -> Refused.refuse 67 "Invalid index specification %s; cannot create an index with v=%s" (Message.value d) (Message.value v))

let check_expiry = function
  | None -> ()
  | Some v -> (
    match Bson.as_float v with
    | None -> Refused.refuse 67 "TTL index 'expireAfterSeconds' option must be numeric, but received a type of '%s'" (Schema.type_name v)
    | Some s when s <= -1. -> Refused.refuse 67 "TTL index 'expireAfterSeconds' option cannot be less than 0"
    | Some _ -> ())

let check_hidden = function
  | None | Some (Bson.Bool _) -> ()
  | Some v -> Refused.refuse 14 "The field 'hidden' must be a bool, but got %s" (Schema.type_name v)

(* The one on the _id is always there, and nothing can be said of it. *)
let is_on_id d =
  let given (name, _) =
    if not (List.mem name [ "key"; "name"; "v"; "ns"; "collation" ] || Fields.flag d "clustered") then
      Refused.refuse 197 "The field '%s' is not valid for an _id index specification. Specification: %s" name (Message.value d)
  in
  match Fields.object_ d "key" with
  | Document [ ("_id", v) ] when Bson.as_float v = Some 1. -> List.iter given (Bson.fields d); true
  | Document [ ("_id", _) ] as keys -> Refused.refuse 2 "The field 'key' for an _id index must be {_id: 1}, but got %s" (Message.value keys)
  | _ -> false

(* What does not say one has that of the collection. *)
let collation ~usual d =
  match Bson.get d "collation" with
  | None -> usual
  | Some (Document []) -> Refused.refuse 2 "The field 'collation' cannot be an empty object."
  | v -> must_be_object "collation" v; Collation.of_bson (Option.get v)

(* The one on [_id] can have no other. *)
let collated ~on_id ~usual d =
  let shown c = Message.value (Option.fold ~none:(Bson.doc [ ("locale", String "simple") ]) ~some:Collation.to_bson c) and own = collation ~usual d in
  if on_id && not (Collation.same own usual) then
    Refused.refuse 2 "The _id index must have the same collation as the collection. Index collation: %s, collection collation: %s" (shown own) (shown usual);
  let others = List.remove_assoc "collation" (Bson.fields d) in
  Bson.Document (others @ Option.fold ~none:[] ~some:(fun c -> [ ("collation", Collation.to_bson c) ]) own)

(* there is no other engine than the one that everybody talks to, for which Burrow stands *)
let check_storage (v : Bson.t) =
  let one : string * Bson.t -> unit = function
    | "wiredTiger", Document _ -> ()
    | name, Document _ -> Refused.refuse 72 "%s is not a registered storage engine for this server" name
    | name, _ -> Refused.refuse 2 "'storageEngine.%s' has to be an embedded document." name
  in
  List.iter one (Bson.fields v)

let check_strict cmd d =
  if Stable.is_strict cmd && Text_index.is_one (Bson.fields (Fields.object_ d "key")) then
    Refused.refuse 323 "text indexes cannot be created with apiStrict: true"

(* A time series has none on the [_id] from the beginning, and one that is made there is as any other. *)
let spec cmd ~kind ~usual d =
  let field = Bson.get d in
  check_known d;
  must_be_object "key" (field "key");
  check_name (field "name");
  List.iter (check_flag d) [ "unique"; "prepareUnique"; "sparse"; "background"; "clustered" ];
  List.iter (check_number d) [ "v"; "bucketSize"; "textIndexVersion" ];
  List.iter (check_text d) [ "default_language"; "language_override" ];
  (match field "storageEngine" with
   | None -> ()
   | Some (Document (_ :: _) as v) -> check_storage v
   | Some _ -> Refused.refuse 67 "\"storageEngine\" options must be a document that is not empty");
  check_hidden (field "hidden");
  check_expiry (field "expireAfterSeconds");
  if field "partialFilterExpression" <> None then must_be_object "partialFilterExpression" (field "partialFilterExpression");
  check_version d;
  check_strict cmd d;
  let of_series = Kind.is_series kind in
  let on_id = (not of_series) && is_on_id d in
  let d = collated ~on_id ~usual d in
  if on_id then None else Some (Key.of_description ~of_series d)

let check_on_id cmd ~usual d =
  if Option.is_some (spec cmd ~kind:Kind.ordinary ~usual d) then
    Refused.refuse 2 "The field 'key' for an _id index must be {_id: 1}, but got %s" (Message.value (Fields.object_ d "key"))

let no_collection = 6100900

let explained d f =
  try f d
  with Refused.Refused (code, why) when code <> no_collection -> Refused.refuse code "Error in specification %s :: caused by :: %s" (Message.value d) why

(* of a time series it is about the buckets *)
let check_buckets c (spec : Key.spec) =
  match Engine.kind c with
  | Series series when spec.kind = Wildcard ->
    let name = ("name", Bson.String spec.name) in
    let shown = Bson.doc [ name; ("key", Bucket_query.keys series spec.keys); ("originalSpec", Bson.doc [ ("key", spec.keys); name ]) ] in
    explained shown (fun _ -> ignore (Bucket_query.index series spec))
  | _ -> ()

(* One that is there already is no mistake, but one that is asked for twice is. If there are more than a collection can have, it is enough
   to say that, as [build] does. *)
let check_alike (wanted : Key.spec list) ~there =
  let rec go before = function
    | (spec : Key.spec) :: rest when List.compare_length_with before Key.most <= 0 ->
      Pace.step ();
      if not (Key.known spec before) then go (spec :: before) rest
      else if Key.known spec there then go before rest
      else Refused.refuse 68 "Identical index already exists: %s" spec.name
    | _ -> ()
  in
  go [] wanted

(* A clustered index comes with its collection: it can only be asked for again. *)
let check_clustered ask name c d =
  if Bson.get d "clustered" = Some (Bool false) then Refused.refuse 6492800 "Value 'false' for field 'clustered' is invalid";
  if Fields.flag d "clustered" then begin
    if not (Fields.flag d "unique") then Refused.refuse 67 "The 'unique' field is required when 'clustered' is specified";
    if Engine.collection_opt (Ask.engine ask) name = None then
      Refused.refuse no_collection "Cannot implicitly create a new collection with createIndex 'clustered' option";
    match Engine.kind c with
    | Clustered _ when Bson.equal (Fields.object_ d "key") (Bson.doc [ ("_id", Int 1) ]) -> ()
    | _ -> Refused.refuse 6243700 "Cannot create index with option 'clustered' that does not match an existing clustered index"
  end

let create_fields = Fields.[ ("indexes", Each Object); ("ignoreUnknownIndexOptions", Flag); ("commitQuorum", Any) ]

let missing c wanted =
  let there = Engine.indexes ~unfinished:true c in
  List.filter (fun spec -> Pace.step (); not (Key.known spec there)) wanted

(* whom it would take too long to look at all documents *)
let check_new ask e c =
  let ns = Ask.namespace ask (Engine.name c) in
  let refuse which = Refused.refuse 263 "Cannot create new indexes on %s collection %s in a multi-document transaction." which ns in
  if Engine.collection_opt e (Engine.name c) <> None then
    if not (Engine.is_own c) then refuse "existing" else if Engine.count e ~most:1 c (Document []) > 0 then refuse "non-empty"

let build (ask : Ask.t) e c (wanted : Key.spec list) =
  let name = Engine.name c and pace = Ask.pace ask and missing = missing c wanted in
  Key.check_number ~of_:(Ask.namespace ask name) ~before:(Engine.number_of_indexes ~unfinished:true c) missing;
  if ask.transaction <> None && missing <> [] then check_new ask e c;
  (* of a unique one all documents are looked at before others write again *)
  if List.exists (fun (spec : Key.spec) -> spec.unique) missing then
    Writing.as_one ask (Writing.into ask name) (fun tx -> Engine.create_indexes e ~tx ~pace c wanted)
  else Engine.create_indexes e ~pace c wanted;
  List.iter (fun (spec : Key.spec) -> Index_uses.made ask.server.uses ~collection:(Engine.uuid c) spec.name) missing

let create (ask : Ask.t) =
  let name = Ask.to_write ask (Ask.collection ask) in
  let e = Ask.engine ask in
  let c = Engine.collection e name in
  Ask.no_view ask c;
  let { Vars.collation = usual; _ } = Engine.vars e c Vars.none in
  (* all are looked at before the first is built *)
  let only_known d = Bson.Document (List.filter (fun (name, _) -> List.mem name known) (Bson.fields d)) in
  let without_unknown = if Fields.flag ask.cmd "ignoreUnknownIndexOptions" then only_known else Fun.id in
  let wanted =
    match Fields.list ask.cmd "indexes" with
    | [] -> Refused.refuse 2 "Must specify at least one index to create"
    | specs -> List.filter_map (fun d -> Pace.step (); explained (without_unknown d) (fun d -> check_clustered ask name c d; spec ask.cmd ~kind:(Engine.kind c) ~usual d)) specs
  in
  List.iter (check_buckets c) wanted;
  check_alike wanted ~there:(Engine.indexes ~unfinished:true c);
  if ask.transaction = None && missing c wanted <> [] then Heed.while_used ask [ name ];
  let is_there = Engine.collection_opt e name <> None and before = Engine.number_of_indexes ~unfinished:true c in
  (* one that this transaction has made counts as well *)
  let made = not is_there || Engine.is_own c in
  if wanted = [] && not is_there then Engine.create_collection e c ();
  build ask e c wanted;
  let after = Engine.number_of_indexes ~unfinished:true c in
  let quorum =
    if ask.server.replica_set = None then [] else [ ("commitQuorum", Option.value ~default:(Bson.str "votingMembers") (Bson.get ask.cmd "commitQuorum")) ]
  in
  Answer.values
    ([ ("numIndexesBefore", Bson.Int before); ("numIndexesAfter", Int after) ]
    @ (if (not is_there) || after > before then [ ("createdCollectionAutomatically", Bson.Bool made) ] else [])
    @ quorum
    @
    if after = before then [ ("note", Bson.str "all indexes already exist") ]
    else if after - before < List.length (Fields.list ask.cmd "indexes") then [ ("note", Bson.str "index already exists") ]
    else [])

(* ---- listing and dropping ---------------------------------------------------------------------------------- *)

let list_fields = Fields.[ ("cursor", Part (make [ ("batchSize", Count) ])); ("includeBuildUUIDs", Any); ("includeIndexBuildInfo", Any) ]

let list ask =
  let name = Ask.collection ask in
  let of_collection () = let _, c = Ask.there ask name in Ask.no_view ask c; described c in
  Batches.listed ask ~ns:(Ask.namespace ask name) (if Ask.is_log ask name then [] else of_collection ())

let search _ = Refused.refuse 31082 "Burrow has no search indexes, which are a part of MongoDB Atlas"

let drop_fields = Fields.[ ("index", Any) ]

let not_the_first c =
  match Engine.kind c with
  | Clustered _ | Series _ -> Refused.refuse 5979800 "It is illegal to drop the clusteredIndex"
  | _ -> Refused.refuse 72 "cannot drop _id index"

let named c name =
  let is_the_first = match Engine.kind c with Clustered { name = given; _ } -> name = given | _ -> name = "_id_" in
  if is_the_first then not_the_first c else List.filter (String.equal name) (Engine.index_names ~unfinished:true c)

(* Several may have the same keys, if they hold other documents or refuse others: then it takes a name to say which. *)
let with_keys c keys ~told =
  match List.filter (fun (spec : Key.spec) -> Bson.equal spec.keys keys) (all c) with
  | _ :: _ :: _ as several ->
    let names = String.concat ", " (List.map (fun spec -> Message.value (shown spec)) several) in
    Refused.refuse 181 "%s%s" (told (Message.value keys) (List.length several)) names
  | one -> one

let is_all : Bson.t option -> bool = function Some (String "*" | Array (String "*" :: _)) -> true | _ -> false

(* the names of those that a command is about, if it does not mean all *)
let to_drop c : Bson.t option -> string list = function
  | Some (String name) -> named c name
  | Some (Array ([] | String _ :: _ as l)) ->
    let one i = function Bson.String name -> named c name | v -> Fields.wrong (Printf.sprintf "dropIndexes.index.%d" i) v " 'string'" in
    List.concat (List.mapi one l)
  | Some (Array _ as v) -> Fields.wrong "dropIndexes.index" v "s '[string]'"
  | Some (Document [ ("_id", _) ]) when Engine.on_id c <> None -> not_the_first c
  | Some (Document _ as keys) ->
    let told keys n = Printf.sprintf "%d indexes found for key: %s, identify by name instead. Conflicting indexes: " n keys in
    List.map (fun (spec : Key.spec) -> spec.name) (with_keys c keys ~told)
  | Some v -> Fields.wrong "dropIndexes.index" v "s '[string, object]'"
  | None -> Fields.missing "dropIndexes" "index"

let drop (ask : Ask.t) =
  let name = Ask.collection ask in
  Heed.while_used ask [ name ];
  let e, c = match Ask.existing ask name with Some there -> there | None -> Refused.refuse 26 "ns not found %s" (Ask.namespace ask name) in
  Ask.no_view ask c;
  let was = Engine.number_of_indexes ~unfinished:true c and index = Bson.get ask.cmd "index" in
  Engine.drop_indexes e ?names:(if is_all index then None else Some (to_drop c index)) c;
  Answer.values (("nIndexesWas", Bson.Int was) :: if is_all index then [ ("msg", Bson.str "non-_id indexes dropped for collection") ] else [])

(* ---- changing one -------------------------------------------------------------------------------------------- *)

let change_fields =
  Fields.(
    make
      [ ("name", Text); ("keyPattern", Object); ("expireAfterSeconds", Number); ("hidden", Truth); ("unique", Truth); ("prepareUnique", Truth);
        ("forceNonUnique", Truth) ])

(* It is made unique in two steps: from the first on no document comes that is like another, and the second waits until those are gone
   that were there before. *)
let of_uniqueness d (spec : Key.spec) =
  let given option = if Fields.there d option then Some (Fields.flag d option) else None in
  let becomes option = [ ((option, Bson.Bool true), [ (option ^ "_new", Bson.Bool true) ]) ] in
  match (given "unique", given "forceNonUnique", given "prepareUnique") with
  | Some false, _, _ -> Refused.refuse 2 "Cannot make index non-unique"
  | _, Some false, _ -> Refused.refuse 2 "'forceNonUnique: false' is not supported"
  | Some true, Some true, _ -> Refused.refuse 72 "collMod does not support 'unique' and 'forceNonUnique' options at the same time"
  | Some true, _, _ when not (Key.guards spec) -> Refused.refuse 72 "Cannot make index unique with 'prepareUnique=false'. Run collMod to set it first."
  | Some true, _, _ -> if Key.is_unique spec then [] else becomes "unique"
  | _, Some true, _ -> if spec.unique then becomes "forceNonUnique" else []
  | None, None, Some _ when Key.is_unique spec -> []
  | None, None, Some _ when Fields.there d "expireAfterSeconds" || Fields.there d "hidden" ->
    Refused.refuse 72 "prepareUnique cannot be combined with any other modification."
  | None, None, Some on when on <> spec.prepare_unique ->
    [ (("prepareUnique", Bson.Bool on), [ ("prepareUnique_old", Bson.Bool spec.prepare_unique); ("prepareUnique_new", Bool on) ]) ]
  | None, None, _ -> []

(* so many bytes are told of those that are in the way *)
let most_told = 8 lsl 20

let check_unlike e c options =
  let name = match Bson.get (Document options) "index" with Some change when Fields.flag change "unique" -> Fields.text change "name" | _ -> None in
  match Option.fold ~none:([], true) ~some:(Engine.alike e c ~bytes:most_told) name with
  | [], _ -> ()
  | groups, all ->
    let why =
      if all then "Please resolve conflicting documents before running collMod again."
      else "Too many conflicting documents were detected. Please resolve them and rerun collMod."
    in
    let violations = Bson.Array (List.map (fun ids -> Bson.doc [ ("ids", Array ids) ]) groups) in
    raise (Answer.Failed { code = 359; why = "Cannot convert the index to unique. " ^ why; more = [ ("violations", violations) ] })

let check_change d (spec : Key.spec) =
  let on_id = spec.name = "_id_" in
  if on_id && Fields.flag d "hidden" then Refused.refuse 2 "can't hide _id index";
  match Fields.number d "expireAfterSeconds" with
  | Some _ when on_id -> Refused.refuse 72 "the _id field does not support TTL indexes"
  | Some _ when spec.expire_after = None && List.compare_length_with (Bson.fields spec.keys) 1 <> 0 ->
    Refused.refuse 72 "TTL indexes are single-field indexes, compound indexes do not support TTL"
  | _ -> ()

let longest = 0x7fffffff

(* what changes of it, and what is said of that *)
let change ask c d =
  let find =
    match (Fields.text d "name", Fields.object_opt d "keyPattern") with
    | Some name, None -> fun () -> List.filter (fun (s : Key.spec) -> s.name = name) (all c)
    | None, Some keys ->
      let told keys n = Printf.sprintf "index keyPattern %s matches %d indexes, must use index name. Conflicting indexes:" keys n in
      fun () -> with_keys c keys ~told
    | Some _, Some _ -> Refused.refuse 72 "Cannot specify both key pattern and name."
    | None, None -> Refused.refuse 72 "Must specify either index name or key pattern."
  in
  if not (List.exists (Fields.there d) [ "expireAfterSeconds"; "hidden"; "unique"; "prepareUnique"; "forceNonUnique" ]) then
    Refused.refuse 72 "no expireAfterSeconds, hidden, unique, or prepareUnique field";
  let expiry = Option.map (min longest) (Fields.number d "expireAfterSeconds") in
  if Option.fold ~none:false ~some:(fun n -> n < 0) expiry then Refused.refuse 72 "TTL index 'expireAfterSeconds' option cannot be less than 0";
  match find () with
  | [] ->
    let what = match Fields.text d "name" with Some name -> name | None -> Message.value (Fields.object_ d "keyPattern") in
    Refused.refuse 27 "cannot find index %s for ns %s" what (Ask.namespace ask (Engine.name c))
  | spec :: _ ->
    check_change d spec;
    let long n = Bson.Int64 (Int64.of_int n) in
    let of_expiry seconds =
      let was = Option.fold ~none:[] ~some:(fun was -> [ ("expireAfterSeconds_old", long (int_of_float was)) ]) spec.expire_after in
      (("expireAfterSeconds", Bson.Int seconds), was @ [ ("expireAfterSeconds_new", long seconds) ])
    in
    let of_hidden hidden = (("hidden", Bson.Bool hidden), [ ("hidden_old", Bson.Bool spec.hidden); ("hidden_new", Bool hidden) ]) in
    let hidden = if Fields.there d "hidden" && Fields.flag d "hidden" <> spec.hidden then [ of_hidden (Fields.flag d "hidden") ] else [] in
    let changes, answers = List.split (Option.to_list (Option.map of_expiry expiry) @ hidden @ of_uniqueness d spec) in
    ((if changes = [] then [] else [ ("index", Bson.Document (("name", String spec.name) :: changes)) ]), List.concat answers)
