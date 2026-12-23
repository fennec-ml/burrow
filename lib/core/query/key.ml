type field = { name : string; path : Path.t; down : bool; is_place : bool }
type kind = Ordered | Hashed | Sphere | Plane | Wildcard | Text

type spec = {
  name : string;
  keys : Bson.t;
  kind : kind;
  fields : field list;
  unique : bool;
  prepare_unique : bool;
  sparse : bool;
  partial : (Bson.t * Matcher.t) option;
  expire_after : float option;
  frame : Cell.frame;
  text : Text_index.t option;
  options : (string * Bson.t) list;
  hidden : bool;
  listed : (string * bool) list;
  collation : Collation.t option;
}

let no_index format = Refused.refuse 67 format

(* ---- what an index may be ------------------------------------------------------ *)

(* [$**] stands for every field, or behind a path for every one below it *)
let split name =
  match List.rev (String.split_on_char '.' name) with
  | "$**" :: above -> (List.rev above, true)
  | parts -> (List.rev parts, false)

let check_name name =
  Path.check_length name;
  if name = "_fts" then no_index "Index key contains an illegal field name: '_fts'";
  let wrong i part = part = "" || (Bson.is_operator_key part && not (i > 0 && Path.is_reference part)) in
  if List.exists Fun.id (List.mapi wrong (fst (split name))) then no_index "Index key contains an illegal field name: %S" name

let kind_of name (v : Bson.t) =
  let wildcard = snd (split name) in
  match (v, Bson.as_float v) with
  | String "hashed", _ when not wildcard -> Hashed
  | String "2dsphere", _ when not wildcard -> Sphere
  | String "2d", _ when not wildcard -> Plane
  | String other, _ -> no_index "Unknown index plugin '%s'" other
  | _, Some d when d = 0. || Float.is_nan d -> no_index "Values in the index key pattern cannot be %s" (Bson.to_string v)
  | _, Some _ -> if wildcard then Wildcard else Ordered
  | _, None -> no_index "Values in the index key pattern cannot be of type %s" (Schema.type_name v)

(* what [partialFilterExpression] can say: nothing with a no in it *)
let rec is_filter (node : Selector.node) =
  match node with
  | And l | Or l -> List.for_all is_filter l
  | Field (_, (Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In _ | Collated _ | Exists | Type _ | Place _ | Never)) -> true
  | Field _ | Nor _ | Text _ | Doc _ -> false

let rec names_in (v : Bson.t) =
  match v with Document l -> List.concat_map (fun (k, v) -> k :: names_in v) l | Array l -> List.concat_map names_in l | _ -> []

let filter ~vars (v : Bson.t) =
  let names = names_in v in
  List.iter (fun name -> if List.mem name names then Refused.refuse 224 "%s is not allowed in this context" name) [ "$expr"; "$jsonSchema" ];
  let m = Matcher.compile ~vars v in
  if Matcher.near m <> None then Refused.refuse 5626500 "$near is not allowed in this context";
  if Matcher.text m <> None then Refused.refuse 2 "$text is not allowed in this context";
  (v, m)

(* the field below which the wildcard stands is in it already, and so is what is under that *)
let overlaps names =
  let above = List.filter_map (fun name -> match split name with (_ :: _ as above), true -> Some (String.concat "." above) | _ -> None) names in
  List.exists (fun a -> List.exists (fun name -> name = a || (String.starts_with ~prefix:(a ^ ".") name && not (snd (split name)))) names) above

(* ---- what is said of places: the version of their index on the earth, or which part of a plane it has ------------ *)

let about_places kind given =
  let number name =
    match List.assoc_opt name given with
    | None -> None
    | Some v -> ( match Bson.as_float v with Some f -> Some (v, f) | None -> Refused.refuse 14 "The field '%s' must be a number, but got %s" name (Schema.type_name v))
  in
  let given name = List.map (fun (v, _) -> (name, v)) (Option.to_list (number name)) in
  match kind with
  | Sphere -> (
    let version = "2dsphereIndexVersion" in
    match number version with
    | None -> (Cell.sphere, [ (version, Bson.Int 4) ])
    | Some (_, f) when List.mem f [ 1.; 2.; 3.; 4. ] -> (Cell.sphere, [ (version, Bson.Int (int_of_float f)) ])
    | Some (v, _) -> no_index "unsupported geo index version { 2dsphereIndexVersion : %s }, only versions: [1,2,3,4] are supported" (Bson.to_string v))
  | Plane ->
    let bits = Option.bind (number "bits") (fun (v, _) -> Num.whole v) in
    let bound name default = Option.fold ~none:default ~some:snd (number name) in
    let from = bound "min" (-180.) and until = bound "max" 180. in
    Option.iter (fun n -> if n < 1 || n > 32 then Refused.refuse 72 "bits for hash must be > 0 and <= 32, but %d bits were specified" n) bits;
    if not (until > from && Float.is_finite (until -. from)) then
      Refused.refuse 72 "region for hash must be valid and have positive area, but [%g, %g] was specified" from until;
    (Cell.plane ~from ~until, Option.fold ~none:[] ~some:(fun n -> [ ("bits", Bson.Int n) ]) bits @ given "min" @ given "max")
  | Ordered | Hashed | Wildcard | Text -> (Cell.sphere, [])

(* What is said of texts means nothing to an index without any, but it is listed. *)
let about_texts given =
  if List.mem_assoc "weights" given then no_index "the field 'weights' can only be specified with text indexes";
  List.filter (fun (name, _) -> name = "default_language" || name = "language_override") given

(* The one on the _id is always there, and nothing can be said of it, not even that it is not sparse. *)
let id_goes_up (keys : Bson.t) = match keys with Document [ ("_id", v) ] -> List.assoc_opt (Bson.as_float v) [ (Some 1., true); (Some (-1.), false) ] | _ -> None
let says_nothing (name, _) = List.mem name [ "key"; "name"; "v"; "ns"; "collation" ]
let no_option = "The option is not valid for an _id index specification"

(* ---- which fields a wildcard stands for ------------------------------------------------------------------------- *)

let projection = "wildcardProjection"

(* the paths that are named, and whether they stay *)
let rec named above (v : Bson.t) =
  match v with Document fields -> List.concat_map (fun (name, v) -> named (above @ Path.names name) v) fields | v -> [ (above, Expr.truthy v) ]

(* The same for all that mean the same. The [_id] does not stay unless it is asked for. *)
let chosen v = List.sort compare (List.filter (( <> ) ([ "_id" ], false)) (named [] v))

let rec is_in above path = match (above, path) with [], _ -> true | a :: above, b :: path -> a = b && is_in above path | _, [] -> false

(* An ordinary field has a place of its own in the index, and is not among those of the wildcard. *)
let check_apart ordinary paths =
  let keeps = List.exists snd (match List.filter (fun (path, _) -> path <> [ "_id" ]) paths with [] -> paths | others -> others) in
  let one name =
    match List.find_opt (fun (path, keep) -> keep = keeps && is_in path (String.split_on_char '.' name)) paths with
    | Some (path, _) when keeps ->
      Refused.refuse 7246208 "Index Key and Wildcard Projection cannot contain overlapping fields, however '%s' index field is overlapping with '%s' wildcardProjection path" name
        (String.concat "." path)
    | None when not keeps -> Refused.refuse 7246210 "wildcardProjection paths must exclude all regular index fields, however '%s' is not excluded" name
    | _ -> ()
  in
  List.iter one ordinary

let about_wildcard fields given =
  let ordinary, wildcards = List.partition (fun (name, _) -> not (snd (split name))) fields in
  match (List.assoc_opt projection given : Bson.t option) with
  | None -> []
  | Some (Document (_ :: _) as v) ->
    if wildcards = [] then Refused.refuse 2 "The field '%s' is only allowed in 'wildcard' indexes" projection;
    if not (List.mem_assoc "$**" wildcards) then Refused.refuse 9 "The field '%s' is only allowed when 'key' is {\"$**\": 1}" projection;
    (try ignore (Projection.choose v) with Refused.Refused (code, why) -> Refused.refuse code "Failed to parse projection: %s :: caused by :: %s" projection why);
    check_apart (List.map fst ordinary) (named [] v);
    [ (projection, v) ]
  | Some (Document []) -> Refused.refuse 9 "The '%s' field can't be an empty object" projection
  | Some v -> Refused.refuse 14 "The field '%s' must be a non-empty object, but got %s" projection (Schema.type_name v)

let option_names = [ projection; "2dsphereIndexVersion"; "bits"; "min"; "max" ] @ Text_index.option_names

let spec ?(unique = false) ?(prepare_unique = false) ?(sparse = false) ?partial ?expire_after ?(options = []) ?(hidden = false) ?(listed = []) ?collation ?stored ~name keys =
  let given = match (keys : Bson.t) with Document l -> l | v -> Refused.refuse 14 "The field 'key' must be an object, but got %s" (Schema.type_name v) in
  let text = if Text_index.is_one given then Some (Text_index.make ?stored given ~options) else None in
  let fields = match text with Some text -> text.ordinary | None -> given in
  let kinds = List.map (fun (name, v) -> check_name name; kind_of name v) fields in
  let partial = Option.map (filter ~vars:{ Vars.none with collation }) partial in
  let number kind = List.length (List.filter (( = ) kind) kinds) and compound = List.compare_length_with given 1 > 0 && fields <> [] in
  let plugins = List.sort_uniq compare (List.filter (( <> ) Ordered) kinds @ if Option.is_some text then [ Text ] else []) in
  let on_id = id_goes_up keys in
  let several = match List.map fst given with [ _ ] | [ "_fts"; "_ftsx" ] -> false | _ -> true in
  let special = unique || sparse || expire_after <> None in
  let whole s = Float.trunc s >= 0. && s < 2147483648. in
  List.iter
    (fun (wrong, code, why) -> if wrong then Refused.refuse code "%s" why)
    [ (given = [], 67, "Index keys cannot be empty");
      (name = "" || String.contains name '\000', 67, "index name cannot be empty, nor contain NUL bytes");
      (name = "*", 2, "The index name '*' is not valid.");
      (name = "_id_" && on_id <> Some true, 2, "The index name '_id_' is reserved for the _id index, which must have key pattern {_id: 1}");
      (on_id <> None && (special || hidden || partial <> None), 197, no_option);
      (on_id = Some false, 2, "The field 'key' for an _id index must be {_id: 1}");
      (not (Option.fold ~none:true ~some:whole expire_after), 67, "TTL index 'expireAfterSeconds' must be within the range of a 32-bit integer");
      (List.length plugins > 1, 67, "Can't use more than one index plugin for a single index.");
      (number Wildcard > 1, 7246201, "Index Key can contain only one wildcard index field");
      (overlaps (List.map fst fields), 7246204, "A wildcard index field should not overlap with other index key fields");
      (number Wildcard = 1 && special, 67, "Index type 'wildcard' does not support 'unique', 'sparse' and 'expireAfterSeconds'");
      (unique && prepare_unique, 67, "cannot create an index with the 'unique' option and the 'prepareUnique' option");
      (sparse && partial <> None, 67, "cannot mix \"partialFilterExpression\" and \"sparse\" options");
      (not (Option.fold ~none:true ~some:(fun (_, m) -> is_filter (Matcher.node m)) partial), 67, "Expression not supported in partial index");
      (number Hashed > 0 && unique, 16764, "Currently hashed indexes cannot guarantee uniqueness. Use a regular index.");
      (several && expire_after <> None, 67, "TTL indexes are single-field indexes, compound indexes do not support TTL");
      (compound && List.mem_assoc "$**" fields && not (List.mem_assoc projection options), 67, "Compound wildcard indexes on all fields must also specify 'wildcardProjection' option");
      (number Hashed > 1, 31303, "A maximum of one index field is allowed to be hashed");
      (number Plane > 1, 16800, "can't have 2 geo fields");
      (number Plane = 1 && List.hd kinds <> Plane, 16801, "2d has to be first in index");
      (List.compare_length_with fields 32 > 0, 13103, "too many compound keys") ];
  let kind = match plugins with [] -> Ordered | kind :: _ -> kind in
  let without_collation name = Option.iter (fun c -> no_index "Index type '%s' does not support collation: %s" name (Bson.to_string (Collation.to_bson c))) collation in
  (match kind with Text -> without_collation "text" | Plane -> without_collation "2d" | _ -> ());
  let frame, about_places = about_places kind options and about_wildcard = about_wildcard fields options in
  let field (name, v) kind = { name; path = Path.parse name; down = Option.fold ~none:false ~some:(fun d -> d < 0.) (Bson.as_float v); is_place = kind = Sphere || kind = Plane } in
  { name;
    keys = (match text with Some text -> text.keys | None -> keys);
    kind;
    fields = List.map2 field fields kinds;
    unique;
    prepare_unique;
    sparse;
    partial;
    expire_after = Option.map Float.trunc expire_after;
    frame;
    text;
    options = (match text with Some text -> text.options | None -> about_wildcard @ about_places @ about_texts options);
    hidden;
    listed;
    collation }

(* ---- as MongoDB writes it ------------------------------------------------------- *)

let description t : (string * Bson.t) list =
  let given name = function None -> [] | Some v -> [ (name, v) ] in
  let flag name on = given name (if on then Some (Bson.Bool true) else None) and listed name = given name (Option.map Bson.bool (List.assoc_opt name t.listed)) in
  let last, options = List.partition (fun (name, _) -> name = projection) t.options in
  [ ("v", Bson.Int 2); ("key", t.keys); ("name", String t.name) ]
  @ listed "background" @ flag "unique" t.unique @ flag "hidden" t.hidden
  @ given "partialFilterExpression" (Option.map fst t.partial)
  @ flag "sparse" t.sparse @ listed "sparse"
  @ given "expireAfterSeconds" (Option.map (fun s -> Bson.Int (int_of_float s)) t.expire_after)
  @ options
  @ given "collation" (Option.map Collation.to_bson t.collation)
  @ flag "prepareUnique" t.prepare_unique @ last

let truth d name = match Bson.get d name with Some (Bool b) -> b | Some v -> Bson.as_float v |> Option.fold ~none:false ~some:(fun f -> f <> 0.) | None -> false

let of_description ?stored d =
  let keys = Option.value ~default:Bson.Null (Bson.get d "key") in
  let default (name, v) = name ^ "_" ^ match (v : Bson.t) with String s -> s | v -> ( match Bson.as_float v with Some f -> Printf.sprintf "%g" f | None -> "") in
  let name = match Bson.get_string d "name" with Some n -> n | None -> String.concat "_" (List.map default (Bson.fields keys)) in
  if id_goes_up keys = Some true && not (List.for_all says_nothing (Bson.fields d)) then Refused.refuse 197 "%s" no_option;
  let listed name = Option.map (fun _ -> (name, truth d name)) (Bson.get d name) in
  spec ?stored ~name keys ~unique:(truth d "unique") ~prepare_unique:(truth d "prepareUnique") ~sparse:(truth d "sparse")
    ?partial:(Bson.get d "partialFilterExpression")
    ?expire_after:(Option.bind (Bson.get d "expireAfterSeconds") Bson.as_float)
    ~options:(List.filter (fun (name, _) -> List.mem name option_names) (Bson.fields d))
    ~hidden:(truth d "hidden")
    ~listed:(List.filter (( <> ) ("sparse", true)) (List.filter_map listed [ "background"; "sparse" ]))
    ?collation:(Option.bind (Bson.get d "collation") Collation.of_bson)

let id =
  { name = "_id_"; keys = Bson.doc [ ("_id", Int 1) ]; kind = Ordered; fields = [ { name = "_id"; path = Path.parse "_id"; down = false; is_place = false } ];
    unique = false; prepare_unique = false; sparse = false; partial = None; expire_after = None; frame = Cell.sphere; text = None; options = [];
    hidden = false; listed = []; collation = None }

let id_in ?name collation = if name = None && collation = None then id else { id with name = Option.value ~default:id.name name; collation }

let is_unique t = t.unique || t.name = id.name
let guards t = is_unique t || t.prepare_unique

let leads_to ?collation field = function
  | { kind = Ordered | Hashed; partial = None; sparse = false; hidden = false; fields = first :: _; collation = its; _ } ->
    String.equal first.name field && Collation.same its collation
  | _ -> false

let known t all =
  let written t = Bson.Document (description { t with listed = List.remove_assoc "background" t.listed }) in
  let paths (t : spec) = Option.map chosen (List.assoc_opt projection t.options) in
  (* the version of an index says how MongoDB has its keys, and the same paths can be written in many ways *)
  let others t = Bson.Document (List.filter (fun (name, _) -> name <> "2dsphereIndexVersion" && name <> projection) (description { t with listed = [] })) in
  let same a b = paths a = paths b && Bson.equal (others a) (others b) in
  (* two may have the same fields if they hold other documents, refuse others, stand for others or have another order *)
  let alike (a : spec) (b : spec) =
    Bson.equal a.keys b.keys && a.unique = b.unique && a.sparse = b.sparse && paths a = paths b && Collation.same a.collation b.collation
    && Option.equal Bson.equal (Option.map fst a.partial) (Option.map fst b.partial)
  in
  let refuse code why o = Refused.refuse code "%s. Requested index: %s, existing index: %s" why (Bson.to_string (written t)) (Bson.to_string (written o)) in
  match List.find_opt (fun (o : spec) -> o.name = t.name) all with
  | _ when Bson.equal t.keys id.keys -> true
  | Some o when same o t -> true
  | Some o when alike o t -> refuse 85 "An equivalent index already exists with the same name but different options" o
  | Some o -> refuse 86 "An existing index has the same name as the requested index" o
  | None -> (
    match List.find_opt (alike t) all with
    | Some o when same o { t with name = o.name } -> Refused.refuse 85 "Index already exists with a different name: %s" o.name
    | Some o -> refuse 85 "An equivalent index already exists with a different name and options" o
    | None ->
      let other = if t.kind = Text then List.find_opt (fun (o : spec) -> o.kind = Text) all else None in
      Option.iter (fun (o : spec) -> no_index "only one text index per collection allowed, found existing text index \"%s\"" o.name) other;
      false)

let most = 64

let check_number ~of_ ~before more =
  let one_too_many = List.nth_opt more (max 0 (most - before)) in
  Option.iter (fun (t : spec) -> no_index "add index fails, too many indexes for %s key:%s" of_ (Bson.to_string t.keys)) one_too_many

(* ---- what it has for a document --------------------------------------------------- *)

let arrays (spec : spec) doc =
  let of_field (f : field) = Path.arrays f.path doc in
  if List.for_all (fun f -> of_field f = 0) spec.fields then [] else List.map of_field spec.fields

let placed (spec : spec) = List.map (fun (f : field) -> (f.path, f.is_place)) spec.fields

(* the ordinary fields of a text index, those before the texts and those after them *)
let around_texts (spec : spec) (text : Text_index.t) doc =
  let value (f : field) =
    if Path.arrays f.path doc <> 0 then Refused.refuse 201 "Field '%s' of text index contains an array in document: %s" f.name (Bson.to_string doc);
    Option.value ~default:Bson.Null (Path.find f.path doc)
  in
  let values = List.mapi (fun at f -> (at < text.before, value f)) spec.fields in
  let those before = List.filter_map (fun (is_before, v) -> if is_before = before then Some v else None) values in
  (those true, those false)

(* A text index has its words in a way of its own, and this only where no two documents may have the same: the same word with the same score, as MongoDB means it. *)
let of_terms spec (text : Text_index.t) doc =
  let before, after = around_texts spec text doc in
  List.map (fun (term, score) -> before @ (Bson.String term :: Float score :: after)) (text.terms doc)

let tuples (spec : spec) doc =
  match spec with
  | { kind = Wildcard; _ } -> []
  | { kind = Text; _ } when not (guards spec) -> []
  | { partial = Some (_, m); _ } when not (Matcher.matches m doc) -> []
  | { text = Some text; _ } -> of_terms spec text doc
  | { kind = Sphere | Plane; frame; _ } -> Placed.tuples frame (placed spec) doc
  | { kind = Hashed; _ } when arrays spec doc <> [] -> Refused.refuse 16766 "hashed indexes do not currently support array values"
  | { sparse; fields; _ } -> Path.tuples ~sparse ~parallel:171 (List.map (fun (f : field) -> f.path) fields) doc

let key_of_term = "u"

let key (spec : spec) values =
  let one (f : field) v =
    if f.is_place then Placed.encode v
    else let e = Key_codec.encode (Collation.entry spec.collation v) in if f.down then Key_codec.complement e else e
  in
  match (spec.fields, values) with
  | _ when spec.kind = Text -> String.concat "" (key_of_term :: List.map Key_codec.encode values)
  | [ f ], [ v ] -> one f v
  | fields, _ -> String.concat "" (List.map2 one (List.filteri (fun n _ -> List.compare_length_with values n > 0) fields) values)

type entries = { keys : string list; arrays : int list }

let none = { keys = []; arrays = [] }

let entries spec doc =
  match tuples spec doc with
  | [] -> none
  | several when spec.kind = Sphere || spec.kind = Plane ->
    { keys = List.sort_uniq String.compare (List.map (key spec) several); arrays = Placed.arrays spec.frame (placed spec) several doc }
  | [ values ] -> { keys = [ key spec values ]; arrays = arrays spec doc }
  | several -> { keys = List.sort_uniq String.compare (List.map (key spec) several); arrays = arrays spec doc }

let rec minus a b =
  match (a, b) with
  | [], _ -> []
  | l, [] -> l
  | x :: a', y :: b' -> ( match String.compare x y with 0 -> minus a' b' | c when c < 0 -> x :: minus a' b | _ -> minus a b')

let values spec doc ~of_key = List.find (fun values -> of_key (key spec values)) (tuples spec doc)
let named (spec : spec) values = List.map2 (fun (name, _) v -> (name, v)) (Bson.fields spec.keys) values
let duplicate (spec : spec) values = Refused.duplicate ~index:spec.name (named spec values)

let reads (spec : spec) =
  let own = List.map (fun (f : field) -> f.path.name) spec.fields in
  let texts = Option.fold ~none:(Some []) ~some:(fun (text : Text_index.t) -> text.reads) spec.text in
  let filter = Option.fold ~none:(Some []) ~some:(fun (_, filter) -> Matcher.fields filter) spec.partial in
  match (texts, filter) with Some texts, Some filter -> Some (own @ texts @ filter) | _ -> None

(* ---- what a text index has for one -------------------------------------------------- *)

let text_document (spec : spec) (text : Text_index.t) ~id doc =
  let is_one = match spec.partial with Some (_, m) -> Matcher.matches m doc | None -> true in
  if is_one then Some { Text_index.id; prefix = fst (Text_index.prefix (fst (around_texts spec text doc))); value = doc; size = text.size doc } else None

let text_change (spec : spec) (text : Text_index.t) ~id ?before ?after () =
  let told doc = Option.bind doc (text_document spec text ~id) in
  (* one that no index can hold may have been there before this one, which nobody uses yet then *)
  let before = try told before with Refused.Refused (code, _) when code <> Text_index.no_library -> None in
  match (before, told after) with
  | None, None -> None
  | Some a, Some b when String.equal a.prefix b.prefix && text.same a.value b.value -> None
  | _, now -> Some now

let untouched (spec : spec) before after =
  let same name = match (Bson.get before name, Bson.get after name) with Some a, Some b -> a == b | None, None -> true | _ -> false in
  spec.partial = None
  && List.for_all (fun (f : field) -> same f.path.name) spec.fields
  && Option.fold ~none:true ~some:(fun (text : Text_index.t) -> text.same before after) spec.text
