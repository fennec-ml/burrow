open Burrow
open Query

(* A number is kept as it was given, and listed in the kind that MongoDB reads it as. *)
let shown spec =
  let one (name, v) =
    match name with
    | "2dsphereIndexVersion" | "finestIndexedLevel" | "coarsestIndexedLevel" | "bits" ->
      (name, Option.fold ~none:v ~some:(fun n -> Bson.Int n) (Num.nearest_int32 v))
    | "min" | "max" | "bucketSize" -> (name, Bson.Float (Num.to_float v))
    | _ -> (name, v)
  in
  Bson.Document (List.map one (Key.description spec))

let on_id c =
  match (Engine.on_id c, Engine.kind c) with
  | None, _ -> []
  (* in a clustered collection the documents themselves are the first one *)
  | Some spec, Clustered { expire_after; _ } ->
    let first, collation = List.partition (fun (name, _) -> name <> "collation") (Key.description spec) in
    let expiry = Option.fold ~none:[] ~some:(fun n -> [ ("expireAfterSeconds", Bson.Int n) ]) expire_after in
    [ Bson.Document (first @ (("unique", Bson.Bool true) :: expiry) @ collation @ [ ("clustered", Bson.Bool true) ]) ]
  | Some spec, _ -> [ shown spec ]

let described c = on_id c @ List.map shown (Engine.indexes ~unfinished:true c)
let all c = Option.to_list (Engine.on_id c) @ Engine.indexes ~unfinished:true c
let unfinished c = let ready = Engine.index_names c in List.filter (fun name -> not (List.mem name ready)) (Engine.index_names ~unfinished:true c)

(* ---- making them -------------------------------------------------------------------------------------- *)

let create_fields = Fields.[ ("indexes", Each Object); ("ignoreUnknownIndexOptions", Truth); ("commitQuorum", Any) ]

(* whom it would take too long to look at all documents *)
let check_new ask e c =
  let ns = Ask.namespace ask (Engine.name c) in
  let refuse which = Refused.refuse 263 "Cannot create new indexes on %s collection %s in a multi-document transaction." which ns in
  if Engine.collection_opt e (Engine.name c) <> None then
    if not (Engine.is_own c) then refuse "existing" else if Engine.count e ~most:1 c (Document []) > 0 then refuse "non-empty"

(* How many members of a replica set have to be ready with an index: there is only one here. *)
let quorum (ask : Ask.t) : Bson.t option =
  match Bson.get ask.cmd "commitQuorum" with
  | None | Some Null -> None
  | Some (String "") -> Refused.refuse 9 "commitQuorum can't be an empty string"
  | Some (String _ as mode) -> Some mode
  | Some v -> (
    match Num.whole v with
    | None -> Fields.wrong "createIndexes.commitQuorum" v "s '[string, double, long, int, decimal]'"
    | Some n when n < 0 || n > 50 -> Refused.refuse 9 "commitQuorum has to be a non-negative number and not greater than 50"
    | Some n -> Some (Int (max 1 n)))

let check_quorum (ask : Ask.t) : Bson.t option -> unit = function
  | None -> ()
  | Some _ when ask.server.replica_set = None -> Refused.refuse 2 "Standalones can't specify commitQuorum"
  | Some (Int 1 | String ("majority" | "votingMembers")) -> ()
  | Some (String mode) -> Refused.refuse 79 "No write concern mode named '%s' found in replica set configuration" mode
  | Some _ -> Refused.refuse 278 "Not enough data-bearing nodes to satisfy commit quorum"

(* ---- what goes wrong while they are made ---- *)

type state = New | Empty | Full

let state (ask : Ask.t) e c =
  if ask.transaction <> None || Engine.collection_opt e (Engine.name c) = None then New
  else if Engine.count e ~most:1 c (Document []) = 0 then Empty
  else Full

(* what has nothing to do with the index *)
let of_the_command = [ 24; 50; 112; 246; 251; 263; 276; 290; 11600; 11601 ]

(* MongoDB has begun when it finds these mistakes, and says so, but not of a new collection. *)
let beginning (ask : Ask.t) c state =
  let build = Message.uuid (Sessions.uuid ()) and its = Message.uuid (Engine.uuid c) in
  let ns = Ask.namespace ask (match Engine.kind c with Series _ -> "system.buckets." ^ Engine.name c | _ -> Engine.name c) in
  let told ~at_first why =
    let how =
      match (state, at_first) with
      | Empty, _ -> Printf.sprintf "index build on empty collection failed: %s :: caused by :: " build
      | Full, Some (n, first) ->
        Printf.sprintf
          "Caught exception during index builder (%s) initialization on namespace %s (%s). %d index specs provided. First index spec: %s :: caused by :: "
          build ns its n (Message.value (Specification.told c first))
      | _ -> ""
    in
    Printf.sprintf "Index build failed: %s: Collection %s ( %s ) :: caused by :: %s%s" build ns its how why
  in
  fun ?at_first f ->
    if state = New then f ()
    else
      try f () with
      | Refused.Refused (code, why) when not (List.mem code of_the_command) -> Refused.refuse code "%s" (told ~at_first why)
      | Answer.Failed e when not (List.mem e.code of_the_command) -> raise (Answer.Failed { e with why = told ~at_first e.why })

(* [others]: that somebody else is building, who has to be waited for *)
let build (ask : Ask.t) e c ~others (missing : Key.spec list) =
  let pace = Ask.pace ask and told = Specification.told c in
  let state = state ask e c in
  let begun = beginning ask c state in
  let ns = Ask.namespace ask (Engine.name c) and before = Engine.number_of_indexes ~unfinished:true c in
  let check known (spec : Key.spec) =
    Pace.step ();
    begun (fun () ->
        if Key.known ~told ~filter:Parsed.selector spec known then
          if state = Full then Refused.refuse 96 "Cannot build two identical indexes. Try again without duplicate indexes."
          else Refused.refuse 68 "Identical index already exists: %s" spec.name;
        Key.check_number ~of_:ns ~before:(before + List.length known) [ spec ]);
    begun ~at_first:(List.length missing, List.hd missing) (fun () -> Key.check_build spec);
    spec :: known
  in
  ignore (List.fold_left check [] missing);
  begun (fun () ->
      if others <> [] then Engine.create_indexes e ~pace c others;
      (* of a unique one all documents are looked at before others write again *)
      if List.exists (fun (spec : Key.spec) -> spec.unique) missing then
        Writing.as_one ask (Writing.into ask (Engine.name c)) (fun tx -> Engine.create_indexes e ~tx ~pace c missing)
      else Engine.create_indexes e ~pace c missing);
  List.iter (fun (spec : Key.spec) -> Index_uses.made ask.server.uses ~collection:(Engine.uuid c) spec.name) missing

let create (ask : Ask.t) =
  let name = Ask.to_write ask (Ask.collection ask) in
  let e = Ask.engine ask in
  let c = Engine.collection e name in
  Ask.no_view ask c;
  let quorum = quorum ask and { Vars.collation = usual; _ } = Engine.vars e c Vars.none in
  let given = List.map (if Fields.flag ask.cmd "ignoreUnknownIndexOptions" then Specification.only_known else Fun.id) (Fields.list ask.cmd "indexes") in
  if given = [] then Refused.refuse 2 "Must specify at least one index to create";
  (* all are looked at before the first is built *)
  let checked = List.map (fun d -> Pace.step (); Specification.check c ~strict:(Stable.is_strict ask.cmd) d) given in
  check_quorum ask quorum;
  let is_there = Engine.collection_opt e name <> None and before = Engine.number_of_indexes ~unfinished:true c in
  let known = Key.known ~told:(Specification.told c) ~filter:Parsed.selector in
  let ready = Engine.indexes c and there = Engine.indexes ~unfinished:true c in
  let not_ready d =
    Pace.step ();
    match Specification.index c ~is_there ~usual d with
    | Some spec when not (known spec there) ->
      if before >= Key.most then Key.check_number ~of_:(Ask.namespace ask name) ~before [ spec ];
      Some (Either.Left spec)
    | Some spec when not (known spec ready) -> Some (Right spec)
    | _ -> None
  in
  let missing, others = List.partition_map Fun.id (List.filter_map not_ready checked) in
  if (not is_there) && List.exists (fun d -> Fields.flag d "clustered") given then
    Refused.refuse 6100900 "Cannot implicitly create a new collection with createIndex 'clustered' option";
  (* one that this transaction has made counts as well *)
  let made = (not is_there) || Engine.is_own c in
  if missing <> [] || others <> [] then begin
    if missing <> [] then if ask.transaction = None then Heed.while_used ask [ name ] else check_new ask e c;
    build ask e c ~others missing
  end
  else if not is_there then Engine.create_collection e c ();
  let after = Engine.number_of_indexes ~unfinished:true c in
  Answer.values
    ([ ("numIndexesBefore", Bson.Int before); ("numIndexesAfter", Int after) ]
    @ (if (not is_there) || after > before then [ ("createdCollectionAutomatically", Bson.Bool made) ] else [])
    @ (if ask.server.replica_set = None then [] else [ ("commitQuorum", Option.value ~default:(Bson.str "votingMembers") quorum) ])
    @
    if after = before then [ ("note", Bson.str "all indexes already exist") ]
    else if after - before < List.length given then [ ("note", Bson.str "index already exists") ]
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
  | Some (Document _ as keys) ->
    let told keys n = Printf.sprintf "%d indexes found for key: %s, identify by name instead. Conflicting indexes: " n keys in
    let is_the_first (spec : Key.spec) = Option.fold ~none:false ~some:(fun (first : Key.spec) -> first.name = spec.name) (Engine.on_id c) in
    List.map (fun (spec : Key.spec) -> if is_the_first spec then not_the_first c else spec.name) (with_keys c keys ~told)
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
