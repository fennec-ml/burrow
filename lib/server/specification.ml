open Burrow
open Query

let value = Message.value
let is_there d name = Bson.get d name <> None
let part d name = Option.value ~default:(Bson.Document []) (Bson.get d name)

(* ---- each field by itself ------------------------------------------------------------------------------ *)

let wrong name what v = Refused.refuse 14 "The field '%s' must be %s, but got %s" name what (Schema.type_name v)
let text name : Bson.t -> unit = function String _ -> () | v -> wrong name "a string" v
let truth name : Bson.t -> unit = function Bool _ -> () | v -> wrong name "a bool" v
let object_ name : Bson.t -> unit = function Document _ -> () | v -> wrong name "an object" v
let number name v = if not (Num.is_number v) then wrong name "a number" v

let flag name : Bson.t -> unit = function
  | Bool _ | Int _ | Int64 _ | Float _ | Decimal128 _ -> ()
  | v -> Refused.refuse 14 "The field '%s has value %s: %s, which is not convertible to bool" name name (value v)

let not_empty name v =
  object_ name v;
  if v = Document [] then Refused.refuse 2 "The field '%s' cannot be an empty object." name

let version d name v =
  number name v;
  match Num.to_int32 v with
  | Some (1 | 2) -> ()
  | Some n -> Refused.refuse 67 "Invalid index specification %s; cannot create an index with v=%d" (value d) n
  | None -> Refused.refuse 2 "Index version must be representable as a 32-bit integer, but got %s" (value v)

(* a time series has places among those of the buckets, which are otherwise as all are *)
let of_buckets = Bson.String "2dsphere_bucket"

let keys ~strict d v =
  let given = Key_pattern.fields v and sphere = Bson.String "2dsphere" in
  let some way = List.exists (fun (_, v) -> Bson.equal v way) given in
  let is_other : string * Bson.t -> bool = function _, String name -> name <> "text" | _ -> false in
  if strict && Text_index.is_one given && not (List.exists is_other given) then Refused.refuse 323 "text indexes cannot be created with apiStrict: true";
  Key_pattern.check ~projected:(is_there d Wildcard.projection) (List.map (fun (name, v) -> (name, if Bson.equal v of_buckets then sphere else v)) given);
  if some of_buckets && some sphere then Refused.refuse 67 "Can't use more than one index plugin for a single index."

(* [ns] and [dropDups] mean nothing any more, and what is said to WiredTiger means nothing to Burrow *)
let known =
  [ "key"; "name"; "unique"; "partialFilterExpression"; "expireAfterSeconds"; "ns"; "dropDups"; "collation"; "hidden"; "clustered"; "prepareUnique" ]
  @ Key.option_names

let only_known d = Bson.Document (List.filter (fun (name, _) -> List.mem name known) (Bson.fields d))

let of_a_clustered = [ "key"; "name"; "unique"; "v"; "clustered"; "expireAfterSeconds" ]

let check_names d =
  let allowed, which = if is_there d "clustered" then (of_a_clustered, "a clustered") else (known, "an") in
  let not_valid (name, _) = Refused.refuse 197 "The field '%s' is not valid for %s index specification. Specification: %s" name which (value d) in
  Option.iter not_valid (List.find_opt (fun (name, _) -> not (List.mem name allowed)) (Bson.fields d))

(* They are looked at in their order, and after them what does not go together. *)
let rec check ~strict d =
  check_names d;
  let one (name, v) =
    match name with
    | "key" -> keys ~strict d v
    | "name" | "default_language" | "language_override" -> text name v
    | "hidden" -> truth name v
    | "unique" | "prepareUnique" | "sparse" | "background" | "clustered" | "dropDups" -> flag name v
    | "v" -> version d name v
    | "bucketSize" | "textIndexVersion" | "2dsphereIndexVersion" | "bits" | "min" | "max" | "finestIndexedLevel" | "coarsestIndexedLevel" -> number name v
    | "weights" -> ( match v with String _ -> () | _ -> object_ name v)
    | "collation" -> not_empty name v
    | "partialFilterExpression" -> object_ name v; ignore (Key.filter v)
    | "wildcardProjection" -> ignore (Wildcard.check (Bson.fields (part d "key")) [ (name, v) ])
    | "originalSpec" -> not_empty name v; check ~strict v
    | _ -> ()
  in
  List.iter one (Bson.fields d);
  check_together d

and check_together d =
  let there = is_there d in
  List.iter (fun name -> if not (there name) then Refused.refuse 9 "The '%s' field is a required property of an index specification" name) [ "key"; "name" ];
  let no format = Printf.ksprintf (fun why -> Refused.refuse 67 "Invalid index specification %s; %s" (value d) why) format in
  if there "clustered" then check_clustered d;
  if there "collation" && Option.bind (Bson.get d "v") Num.to_int32 = Some 1 then no "cannot create an index with the 'collation' option and v=1";
  if there "weights" && not (Text_index.is_one (Bson.fields (part d "key"))) then no "the field 'weights' can only be specified with text indexes";
  if Fields.flag d "unique" && Fields.flag d "prepareUnique" then no "cannot create an index with the 'unique' option and the 'prepareUnique' option"

and check_clustered d =
  if not (Fields.flag d "clustered") then Refused.refuse 6492800 "Value 'false' for field 'clustered' is invalid";
  if Bson.get d "unique" <> Some (Bool true) then Refused.refuse 67 "The 'unique' field is required when 'clustered' is specified"

let check_expiry d =
  let told why = Refused.refuse 67 ". Index spec: %s :: caused by :: TTL index 'expireAfterSeconds' %s" (value d) why in
  let refuse format = Printf.ksprintf told format in
  let one v =
    match Key.seconds v with
    | None -> refuse "option must be numeric, but received a type of '%s" (Schema.type_name v)
    | Some s when Float.is_nan s -> refuse "option must not be NaN"
    | Some s when s <= -1. -> refuse "option cannot be less than 0"
    | Some s -> if s >= 2147483648. then refuse "must be within the range of a 32-bit integer"
  in
  Option.iter one (Bson.get d "expireAfterSeconds")

(* there is no other engine than the one that everybody talks to, for which Burrow stands *)
let check_engines (v : Bson.t) =
  let one : string * Bson.t -> unit = function
    | "wiredTiger", Document _ -> ()
    | name, Document _ -> Refused.refuse 72 "%s is not a registered storage engine for this server" name
    | name, _ -> Refused.refuse 2 "'storageEngine.%s' has to be an embedded document." name
  in
  List.iter one (Bson.fields v)

let check_storage : Bson.t -> unit = function
  | Document [] -> Refused.refuse 67 "Empty \"storageEngine\" options are invalid. Please remove the field or include valid options."
  | Document _ as v -> check_engines v
  | _ -> Refused.refuse 67 "\"storageEngine\" options must be a document if present"

(* ---- of a time series --------------------------------------------------------------------------------- *)

let is_measured series (path, _) = Bucket_query.is_measured series path

let is_about_meta series filter =
  let is_meta path = match Bucket_query.field series path with Meta _ -> true | Time | Own _ -> false in
  Option.fold ~none:false ~some:(fun paths -> paths <> [] && List.for_all is_meta paths) (Matcher.paths (Matcher.compile filter))

let rec check_filter (series : Kind.series) (condition : string * Bson.t) =
  match condition with
  | ("$and" | "$or"), Array l -> List.iter (fun v -> List.iter (check_filter series) (Bson.fields v)) l
  | ("$expr" | "$comment"), _ -> ()
  | "$nor", _ when is_about_meta series (Document [ condition ]) -> ()
  | path, v when path = series.time || Bucket_query.is_measured series path -> (
    match v with
    | Document ((name, _) :: _ as asked) when Bson.is_operator_key name && not (Bson.is_operator_key path) -> List.iter (check_measured series path) asked
    | v -> check_measured series path ((if Bson.is_operator_key path then path else "$eq"), v))
  | _ -> ()

(* Of the measurements of a bucket only the least and the greatest value is known. *)
and check_measured series path (operator, v) =
  let as_read = if Bson.is_operator_key path then Bson.Document [ (path, v) ] else Parsed.on path operator v in
  let refuse ?(shown = as_read) why =
    Refused.refuse 5916301 "Error translating non-metadata time-series predicate to operate on buckets: %s: %s" why (value shown)
  in
  let compare operator : Bson.t -> unit = function
    | Null -> refuse "can't handle comparison to null"
    | Document _ | Array _ -> refuse "operand can't be an object or array"
    | Date _ -> ()
    | v -> if path = series.time then refuse ~shown:(Parsed.on path operator v) "can't handle comparison of time field to a non-Date type"
  in
  let among : Bson.t -> unit = function
    | Regex _ -> refuse "can't handle $regex predicate (inside $in predicate)"
    | Null -> refuse "can't handle {$eq: null} predicate (inside $in predicate)"
    | v -> compare "$eq" v
  in
  match (operator, v) with
  | ("$eq" | "$lt" | "$lte" | "$gt" | "$gte"), v when (match v with Regex _ -> false | _ -> true) -> compare operator v
  | "$in", Array l -> List.iter among l
  | "$all", Array (_ :: _ as l) ->
    let one : Bson.t -> string * Bson.t = function Document [ (("$elemMatch", _) as one) ] -> one | v -> ("$eq", v) in
    List.iter (fun v -> check_measured series path (one v)) l
  | ("$geoWithin" | "$geoIntersects"), _ -> ()
  | "$exists", v when Expr.truthy v -> ()
  | _ -> (
    match Parsed.conditions (Document [ (path, if operator = path then v else Document [ (operator, v) ]) ]) with
    | shown :: _ -> refuse ~shown "can't handle this predicate"
    | [] -> ())

let check_series_keys (series : Kind.series) (v : Bson.t) =
  let fields = Bson.fields v in
  if Text_index.is_one fields then Refused.refuse 72 "Text indexes are not supported on time-series collections";
  if fields = [] then Refused.refuse 67 "BadValue: Empty object is not a valid index spec";
  let one ((path, way) as field) =
    let refuse where or_so =
      Refused.refuse 67
        "BadValue: Invalid index spec for time-series collection: %s. Indexes on %s must be ascending or descending (numbers only)%s: %s: %s"
        (value v) where or_so path (value way)
    in
    if not (Num.is_number way) then
      if path = series.time then refuse "the time field" ""
      else if is_measured series field && way <> String "2dsphere" then refuse "measurement fields" ", or '2dsphere'"
  in
  List.iter one fields

let check_series (series : Kind.series) d =
  let keys = Bson.fields (part d "key") in
  let one : string * Bson.t -> unit = function
    | (("key" | "partialFilterExpression") as name), (Bson.Null | Bool _ | Int _ | Int64 _ | Float _ | String _ | Array _) ->
      Refused.refuse 10065 "invalid parameter: expected an object (%s)" name
    | "partialFilterExpression", filter -> List.iter (check_filter series) (Bson.fields filter)
    | "unique", v -> if Expr.truthy v then Refused.refuse 72 "Unique indexes are not supported on time-series collections"
    | "sparse", _ -> if List.exists (is_measured series) keys then Refused.refuse 72 "Sparse indexes are not supported on time-series measurements"
    | "key", v -> check_series_keys series v
    | _ -> ()
  in
  List.iter one (Bson.fields d);
  if is_there d "expireAfterSeconds" then begin
    if not (Option.fold ~none:false ~some:(is_about_meta series) (Bson.get d "partialFilterExpression")) then
      Refused.refuse 72 "TTL indexes on time-series collections require a partialFilterExpression on the metaField";
    match keys with
    | [ (path, _) ] when path = series.time -> ()
    | [ _ ] -> Refused.refuse 72 "TTL indexes on non-time fields are not supported on time-series collections"
    | _ -> Refused.refuse 67 "%s. Index spec: %s" Key.one_date (value (Document keys))
  end

let filter_of_buckets series filter =
  let called path = match Bucket_query.field series path with Meta path -> path | Time | Own _ -> path in
  let rec go : Bson.t -> Bson.t = function
    | Document fields -> Document (List.map (fun (name, v) -> if Bson.is_operator_key name then (name, go v) else (called name, v)) fields)
    | Array l -> Array (List.map go l)
    | v -> v
  in
  go (Parsed.selector filter)

(* What MongoDB makes of it, and has in its messages: the same for the buckets, with what was asked for behind if that is of the measurements.
   What it makes of a filter of these is known to nobody else. *)
let of_the_buckets series d =
  let given = part d "key" in
  let filter v = match is_about_meta series v with true -> filter_of_buckets series v | false | (exception Refused.Refused _) -> v in
  let others = List.map (function (("partialFilterExpression" as name), v) -> (name, filter v) | field -> field) (List.remove_assoc "key" (Bson.fields d)) in
  let is_own = List.exists (is_measured series) (Bson.fields given) in
  Bson.Document (others @ [ ("key", Bucket_query.keys series given) ] @ if is_own then [ ("originalSpec", d) ] else [])

(* ---- all of it ------------------------------------------------------------------------------------------- *)

let with_version d = if is_there d "v" then d else Bson.Document (Bson.fields d @ [ ("v", Bson.Int 2) ])

let completed d = Bson.Document (List.map (function "originalSpec", d -> ("originalSpec", with_version d) | field -> field) (Bson.fields (with_version d)))

let told c (spec : Key.spec) =
  match (Engine.kind c, Key.told spec) with
  | Series series, Document fields ->
    let version, others = List.partition (fun (name, _) -> name = "v") fields in
    let translated = Bson.fields (of_the_buckets series (Document others)) in
    let original = List.filter (fun (name, _) -> name = "originalSpec") translated and keys = List.assoc "key" translated in
    let in_place = List.map (function "key", _ -> ("key", keys) | field -> field) others in
    Bson.Document (version @ in_place @ List.map (fun (name, d) -> (name, with_version d)) original)
  | _, told -> told

(* What does not say one has that of the collection, but for those of an older version, which have none. *)
let collation ~usual d =
  match Option.bind (Bson.get d "v") Num.to_int32 with
  | Some 1 -> None
  | _ -> Option.fold ~none:usual ~some:Collation.of_bson (Bson.get d "collation")

let with_collation own d =
  let others = List.remove_assoc "collation" (Bson.fields d) in
  Bson.Document (others @ Option.fold ~none:[] ~some:(fun c -> [ ("collation", Collation.to_bson c) ]) own)

let caused d f =
  try f () with Refused.Refused (code, why) when code <> 10396001 -> Refused.refuse code "Error in specification %s :: caused by :: %s" (value d) why

let drawn c d =
  let filter = part d "partialFilterExpression" in
  Filter_tree.refused (match Engine.kind c with Series series -> filter_of_buckets series filter | _ -> filter)

(* Of a number of mistakes MongoDB does not say in which specification they are. *)
let refusing ?(why_not = Fun.const "") ~given told f =
  try f () with
  | Refused.Refused (67, why) when why = Key.one_date -> Refused.refuse 67 "%s. Index spec: %s" why (value given)
  | Refused.Refused (67, why) when why = Key.no_filter -> caused told (fun () -> Refused.refuse 67 "%s: %s" why (why_not ()))
  | Refused.Refused ((2 | 197 | 13103), _) as alone -> raise alone
  | Refused.Refused _ as e -> caused told (fun () -> raise e)

(* ---- the first one, of which nothing can be said --------------------------------------------------------- *)

let is_first d = Key.is_on_id (part d "key")

let check_first_one told =
  let not_valid (name, _) = Refused.refuse 197 "The field '%s' is not valid for an _id index specification. Specification: %s" name (value (completed told)) in
  Option.iter not_valid (List.find_opt (fun field -> not (Key.says_nothing field)) (Bson.fields told))

let check_name ?of_series d = Key.check_name ?of_series ~name:(Option.value ~default:"" (Fields.text d "name")) (part d "key")
let is_clustered d = Fields.flag d "clustered"
let no_such_one () = Refused.refuse 6243700 "Cannot create index with option 'clustered' that does not match an existing clustered index"

let check_first ~usual given =
  check ~strict:false given;
  check_expiry given;
  let own = collation ~usual given in
  let told = with_collation own (completed given) in
  if is_clustered given then caused told (fun () -> check_names told; no_such_one ());
  if not (is_first given) then Refused.refuse 2 "The field 'key' for an _id index must be {_id: 1}, but got %s" (value (part given "key"));
  if not (Collation.same own usual) then Refused.refuse 2 "'idIndex' must have the same collation as the collection.";
  check_first_one given;
  if Fields.text given "name" <> Some "*" then refusing ~given told (fun () -> check_name given)

(* ---- all of it ------------------------------------------------------------------------------------------- *)

let check_same_collation ~usual own =
  let shown c = value (Option.fold ~none:(Bson.doc [ ("locale", String "simple") ]) ~some:Collation.to_bson c) in
  if not (Collation.same own usual) then
    Refused.refuse 2 "The _id index must have the same collation as the collection. Index collation: %s, collection collation: %s" (shown own) (shown usual)

(* A clustered index comes with its collection: it can only be asked for again. *)
let is_the_clustered c ~is_there told =
  match Engine.kind c with
  | Clustered _ when is_first told ->
    if Num.to_int32 (part told "v") <> Some 2 then
      Refused.refuse 6100908 "Cannot create an index with the same key pattern as the collection's clusteredIndex but a different 'v' field";
    true
  | Clustered { name; _ } when Fields.text told "name" = Some name && not (is_clustered told) ->
    let its = Bson.doc [ ("v", Int 2); ("key", Key.id.keys); ("name", String name); ("unique", Bool true) ] in
    Refused.refuse 6100906
      "Cannot create an index where the name matches the clusteredIndex but the key does not - indexSpec: %s, clusteredIndex: %s" (value told) (value its)
  | _ -> is_clustered told && ((not is_there) || no_such_one ())

type checked = { given : Bson.t; described : Bson.t }

let check c ~strict given =
  let described = match Engine.kind c with Series series -> check_series series given; of_the_buckets series given | _ -> given in
  caused described (fun () -> check ~strict described);
  check_expiry described;
  { given; described }

let index c ~is_there ~usual { given; described = d } =
  let of_series = Kind.is_series (Engine.kind c) in
  let own =
    try collation ~usual d
    with Refused.Refused (code, why) ->
      Refused.refuse code "failed to add collation information to index spec for index creation: %s :: caused by :: %s" (value (completed d)) why
  in
  let told = with_collation own (completed d) in
  let is_the_first = is_first d && (not of_series) && not (is_clustered d) in
  if is_the_first then begin check_first_one d; check_same_collation ~usual own end;
  if is_clustered d then caused told (fun () -> check_names told);
  let make () =
    check_name ~of_series d;
    if is_the_first || is_the_clustered c ~is_there told then None
    else Some (Key.of_description ~of_series (if of_series then with_collation own given else told))
  in
  let spec = refusing ~why_not:(fun () -> drawn c given) ~given told make in
  if Option.is_some spec then Option.iter (fun v -> caused told (fun () -> check_storage v)) (Bson.get d "storageEngine");
  spec
