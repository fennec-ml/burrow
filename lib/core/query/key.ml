type field = { name : string; path : Path.t; down : bool; is_place : bool }
type kind = Ordered | Hashed | Sphere | Plane | Wildcard | Text
type view = Values of string | Below of string | Beginning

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
  wildcard : wildcard option;
}

and wildcard = { paths : Wildcard.t; before : int; part : part option }
and part = { whole : spec; view : view; at : string list }

let no_index format = Refused.refuse 67 format

(* ---- what an index may be ------------------------------------------------------ *)

let split = Wildcard.split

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
  Matcher.check_unordered m;
  if Matcher.has_text m then Refused.refuse 2 "$text is not allowed in this context";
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

(* The one on the _id is always there, and nothing can be said of it, not even that it is not sparse. Only a time series has none. *)
let first = "_id_"
let id_goes_up (keys : Bson.t) = match keys with Document [ ("_id", v) ] -> List.assoc_opt (Bson.as_float v) [ (Some 1., true); (Some (-1.), false) ] | _ -> None
let says_nothing (name, _) = List.mem name [ "key"; "name"; "v"; "ns"; "collation" ]
let no_option = "The option is not valid for an _id index specification"

let option_names = [ Wildcard.projection; "2dsphereIndexVersion"; "bits"; "min"; "max" ] @ Text_index.option_names

let spec ?(unique = false) ?(prepare_unique = false) ?(sparse = false) ?partial ?expire_after ?(options = []) ?(hidden = false) ?(listed = []) ?collation ?stored ?(of_series = false) ~name keys =
  let given = match (keys : Bson.t) with Document l -> l | v -> Refused.refuse 14 "The field 'key' must be an object, but got %s" (Schema.type_name v) in
  let text = if Text_index.is_one given then Some (Text_index.make ?stored given ~options) else None in
  let fields = match text with Some text -> text.ordinary | None -> given in
  let kinds = List.map (fun (name, v) -> check_name name; kind_of name v) fields in
  let partial = Option.map (filter ~vars:{ Vars.none with collation }) partial in
  let number kind = List.length (List.filter (( = ) kind) kinds) and compound = List.compare_length_with given 1 > 0 && fields <> [] in
  let plugins = List.sort_uniq compare (List.filter (( <> ) Ordered) kinds @ if Option.is_some text then [ Text ] else []) in
  let on_id = if of_series then None else id_goes_up keys in
  let several = match List.map fst given with [ _ ] | [ "_fts"; "_ftsx" ] -> false | _ -> true in
  let special = unique || sparse || expire_after <> None in
  let whole s = Float.trunc s >= 0. && s < 2147483648. in
  List.iter
    (fun (wrong, code, why) -> if wrong then Refused.refuse code "%s" why)
    [ (given = [], 67, "Index keys cannot be empty");
      (name = "" || String.contains name '\000', 67, "index name cannot be empty, nor contain NUL bytes");
      (name = "*", 2, "The index name '*' is not valid.");
      (name = first && on_id <> Some true, 2, "The index name '_id_' is reserved for the _id index, which must have key pattern {_id: 1}");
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
      ( compound && List.mem_assoc "$**" fields && not (List.mem_assoc Wildcard.projection options),
        67,
        "Compound wildcard indexes on all fields must also specify 'wildcardProjection' option" );
      (number Hashed > 1, 31303, "A maximum of one index field is allowed to be hashed");
      (number Plane > 1, 16800, "can't have 2 geo fields");
      (number Plane = 1 && List.hd kinds <> Plane, 16801, "2d has to be first in index");
      (List.compare_length_with fields 32 > 0, 13103, "too many compound keys") ];
  let kind = match plugins with [] -> Ordered | kind :: _ -> kind in
  let without_collation name = Option.iter (fun c -> no_index "Index type '%s' does not support collation: %s" name (Bson.to_string (Collation.to_bson c))) collation in
  (match kind with Text -> without_collation "text" | Plane -> without_collation "2d" | _ -> ());
  let frame, about_places = about_places kind options and about_wildcard = Wildcard.check fields options in
  let field (name, v) kind = { name; path = Path.parse name; down = Option.fold ~none:false ~some:(fun d -> d < 0.) (Bson.as_float v); is_place = kind = Sphere || kind = Plane } in
  let wildcard before = let name, _ = List.nth fields before in { paths = Wildcard.make name about_wildcard; before; part = None } in
  { name = (if on_id = Some true then first else name);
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
    collation;
    wildcard = Option.map wildcard (List.find_index (( = ) Wildcard) kinds) }

(* ---- as MongoDB writes it ------------------------------------------------------- *)

let description t : (string * Bson.t) list =
  let given name = function None -> [] | Some v -> [ (name, v) ] in
  let flag name on = given name (if on then Some (Bson.Bool true) else None) and listed name = given name (Option.map Bson.bool (List.assoc_opt name t.listed)) in
  let last, options = List.partition (fun (name, _) -> name = Wildcard.projection) t.options in
  [ ("v", Bson.Int 2); ("key", t.keys); ("name", String t.name) ]
  @ listed "background" @ flag "unique" t.unique @ flag "hidden" t.hidden
  @ given "partialFilterExpression" (Option.map fst t.partial)
  @ flag "sparse" t.sparse @ listed "sparse"
  @ given "expireAfterSeconds" (Option.map (fun s -> Bson.Int (int_of_float s)) t.expire_after)
  @ options
  @ given "collation" (Option.map Collation.to_bson t.collation)
  @ flag "prepareUnique" t.prepare_unique @ last

let truth d name = match Bson.get d name with Some (Bool b) -> b | Some v -> Bson.as_float v |> Option.fold ~none:false ~some:(fun f -> f <> 0.) | None -> false

let usual_name keys =
  let one (name, v) = name ^ "_" ^ match (v : Bson.t) with String s -> s | v -> ( match Bson.as_float v with Some f -> Printf.sprintf "%g" f | None -> "") in
  String.concat "_" (List.map one (Bson.fields keys))

let of_description ?stored ?(of_series = false) d =
  let keys = Option.value ~default:Bson.Null (Bson.get d "key") in
  let name = match Bson.get_string d "name" with Some n -> n | None -> usual_name keys in
  if (not of_series) && id_goes_up keys = Some true && not (List.for_all says_nothing (Bson.fields d)) then Refused.refuse 197 "%s" no_option;
  let listed name = Option.map (fun _ -> (name, truth d name)) (Bson.get d name) in
  spec ?stored ~of_series ~name keys ~unique:(truth d "unique") ~prepare_unique:(truth d "prepareUnique") ~sparse:(truth d "sparse")
    ?partial:(Bson.get d "partialFilterExpression")
    ?expire_after:(Option.bind (Bson.get d "expireAfterSeconds") Bson.as_float)
    ~options:(List.filter (fun (name, _) -> List.mem name option_names) (Bson.fields d))
    ~hidden:(truth d "hidden")
    ~listed:(List.filter (( <> ) ("sparse", true)) (List.filter_map listed [ "background"; "sparse" ]))
    ?collation:(Option.bind (Bson.get d "collation") Collation.of_bson)

let id =
  { name = first; keys = Bson.doc [ ("_id", Int 1) ]; kind = Ordered; fields = [ { name = "_id"; path = Path.parse "_id"; down = false; is_place = false } ];
    unique = false; prepare_unique = false; sparse = false; partial = None; expire_after = None; frame = Cell.sphere; text = None; options = [];
    hidden = false; listed = []; collation = None; wildcard = None }

let id_in ?name collation = if name = None && collation = None then id else { id with name = Option.value ~default:id.name name; collation }

let is_unique t = t.unique || t.name = id.name

(* a mongod takes it for one on [$**], and does nothing about it *)
let guards t = is_unique t || (t.prepare_unique && t.kind <> Wildcard)

let leads_to ?collation field = function
  | { kind = Ordered | Hashed; partial = None; sparse = false; hidden = false; fields = first :: _; collation = its; _ } ->
    String.equal first.name field && Collation.same its collation
  | _ -> false

let has_path ?collation path = function
  | { wildcard = Some { paths; before = 0; part = None }; partial = None; hidden = false; collation = its; _ } ->
    Option.is_some (Wildcard.place paths path ~known:(Fun.const 0)) && Collation.same its collation
  | _ -> false

let known t all =
  let written t = Bson.Document (description { t with listed = List.remove_assoc "background" t.listed }) in
  let paths (t : spec) = Option.map Wildcard.chosen (List.assoc_opt Wildcard.projection t.options) in
  (* the version of an index says how MongoDB has its keys, and the same paths can be written in many ways *)
  let is_compared (name, _) = name <> "2dsphereIndexVersion" && name <> Wildcard.projection in
  let others t = Bson.Document (List.filter is_compared (description { t with listed = [] })) in
  let same a b = paths a = paths b && Bson.equal (others a) (others b) in
  (* two may have the same fields if they hold other documents, refuse others, stand for others or have another order *)
  let alike (a : spec) (b : spec) =
    Bson.equal a.keys b.keys && a.unique = b.unique && a.sparse = b.sparse && paths a = paths b && Collation.same a.collation b.collation
    && Option.equal Bson.equal (Option.map fst a.partial) (Option.map fst b.partial)
  in
  let refuse code why o = Refused.refuse code "%s. Requested index: %s, existing index: %s" why (Bson.to_string (written t)) (Bson.to_string (written o)) in
  match List.find_opt (fun (o : spec) -> o.name = t.name) all with
  | _ when String.equal t.name first -> true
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

(* One on [$**] has entries of another make, and no two documents are ever kept apart by it. *)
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

let path_name = "$_path"

let encoded (spec : spec) (f : field) v =
  if f.is_place then Placed.encode v
  else
    let e = Key_codec.encode (if f.name == path_name then v else Collation.entry spec.collation v) in
    if f.down then Key_codec.complement e else e

let key (spec : spec) values =
  match (spec.fields, values) with
  | _ when spec.kind = Text -> String.concat "" (key_of_term :: List.map Key_codec.encode values)
  | [ f ], [ v ] -> encoded spec f v
  | fields, _ -> String.concat "" (List.map2 (encoded spec) (List.filteri (fun n _ -> List.compare_length_with values n > 0) fields) values)

type entries = { keys : string list; arrays : int list; paths : (string * int) list }

let none = { keys = []; arrays = []; paths = [] }

let part (spec : spec) = Option.bind spec.wildcard (fun (w : wildcard) -> w.part)
let declared spec = match part spec with Some { whole; _ } -> whole | None -> spec

(* An array has no place in the ordinary fields of an index on [$**]. *)
let beside (f : field) doc =
  if Path.arrays f.path doc <> 0 then begin
    let is_at_end = Path.find f.path doc <> None in
    let name = if is_at_end then List.hd (List.rev (String.split_on_char '.' f.name)) else f.name in
    Refused.refuse 7246301 "field %s cannot be indexed as an array (multikey)" name
  end;
  Path.find f.path doc

(* Each path with its value, and what the ordinary fields have. A document that has only these is there for them. *)
let read_paths (spec : spec) { paths; before; _ } doc =
  let values, noted = Wildcard.values paths doc and ordinary = List.filteri (fun n _ -> n <> before) spec.fields in
  let there = List.map (fun f -> (f, beside f doc)) ordinary in
  let is_empty = List.is_empty values && List.for_all (fun (_, v) -> Option.is_none v) there in
  (values, noted, List.map (fun (f, v) -> (f, Option.value ~default:Bson.Null v)) there, is_empty)

let by_paths ~whole (spec : spec) ({ before; _ } as paths) doc =
  let values, noted, there, is_empty = read_paths spec paths doc and wildcard = List.nth spec.fields before in
  if is_empty then none
  else
    let encodings = List.map (fun (f, v) -> encoded spec f v) there in
    let part is_in = String.concat "" (List.filteri (fun n _ -> is_in n) encodings) in
    let start = part (fun n -> n < before) and rest = part (fun n -> n >= before) in
    let noted = ref noted and last = ref ("", "") in
    (* the elements of an array have the same path *)
    let begun path =
      if path != fst !last then last := (path, start ^ Key_codec.encode (String path));
      snd !last
    in
    let key ~path ~begun v =
      let key = String.concat "" [ begun; encoded spec wildcard v; rest ] in
      if String.length key >= whole then noted := Wildcard.note (if String.length begun >= whole then "" else path) Wildcard.long !noted;
      key
    in
    let keys =
      match values with
      | [] -> [ key ~path:"" ~begun:(start ^ Key_codec.encode Min_key) Min_key ]
      | _ -> List.sort_uniq String.compare (List.map (fun (path, v) -> key ~path ~begun:(begun path) v) values)
    in
    { keys; arrays = []; paths = !noted }

let rows (spec : spec) doc =
  match (declared spec, part spec) with
  | { wildcard = Some ({ before; _ } as paths); _ } as whole, part ->
    let values, _, there, is_empty = read_paths whole paths doc in
    let first, beyond = List.partition_map Fun.id (List.mapi (fun n (_, v) -> if n < before then Either.Left v else Right v) there) in
    let row (path, v) = first @ (path :: (match part with Some { view = Beginning; _ } -> [] | _ -> [ v ])) @ beyond in
    if is_empty then [] else if List.is_empty values then [ row (Min_key, Min_key) ] else List.map (fun (path, v) -> row (Bson.String path, v)) values
  | spec, _ -> tuples spec doc

let rec entries ?(whole = max_int) (spec : spec) doc =
  match spec with
  | { wildcard = Some { part = Some part; _ }; _ } -> entries ~whole part.whole doc
  | { partial = Some (_, m); wildcard = Some _; _ } when not (Matcher.matches m doc) -> none
  | { wildcard = Some wildcard; _ } -> by_paths ~whole spec wildcard doc
  | _ -> (
    match tuples spec doc with
    | [] -> none
    | several when spec.kind = Sphere || spec.kind = Plane ->
      { none with keys = List.sort_uniq String.compare (List.map (key spec) several); arrays = Placed.arrays spec.frame (placed spec) several doc }
    | [ values ] -> { none with keys = [ key spec values ]; arrays = arrays spec doc }
    | several -> { none with keys = List.sort_uniq String.compare (List.map (key spec) several); arrays = arrays spec doc })

let rec minus a b =
  match (a, b) with
  | [], _ -> []
  | l, [] -> l
  | x :: a', y :: b' -> ( match String.compare x y with 0 -> minus a' b' | c when c < 0 -> x :: minus a' b | _ -> minus a b')

let values spec doc ~of_key = List.find (fun values -> of_key (key spec values)) (tuples spec doc)
let named (spec : spec) values = List.map2 (fun (name, _) v -> (name, v)) (Bson.fields spec.keys) values
let duplicate (spec : spec) values = Refused.duplicate ~index:spec.name ~keys:spec.keys (named spec values)

(* the fields that have a place of their own, which [$**] has not *)
let own_fields (spec : spec) =
  match spec.wildcard with
  | None -> spec.fields
  | Some { before; part = None; _ } -> List.filteri (fun n _ -> n <> before) spec.fields
  | Some { part = Some _; _ } -> List.filter (fun (f : field) -> f.name != path_name) spec.fields

let tops_of = function { part = Some { view = Values _ | Below _; _ }; _ } -> Some [] | { paths; _ } -> Wildcard.tops paths

let reads (spec : spec) =
  let own = List.map (fun (f : field) -> f.path.name) (own_fields spec) in
  let texts = Option.fold ~none:(Some []) ~some:(fun (text : Text_index.t) -> text.reads) spec.text in
  let filter = Option.fold ~none:(Some []) ~some:(fun (_, filter) -> Matcher.fields filter) spec.partial in
  let paths = Option.fold ~none:(Some []) ~some:tops_of spec.wildcard in
  match (texts, filter, paths) with Some texts, Some filter, Some paths -> Some (own @ texts @ filter @ paths) | _ -> None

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

(* The bytes of a series are wrapped anew when anything else of it changes. *)
let is_same (v : Bson.t) (w : Bson.t) = v == w || match (v, w) with Binary a, Binary b -> a.data == b.data && a.subtype = b.subtype | _ -> false

(* The names of fields that are not the same ones as before, or not in the same order. What is left lies in both one behind the other, and an update
   leaves most of a document as it was, down to the pairs in its list. *)
let rec altered names before after =
  match (before, after) with
  | _ when before == after -> names
  | ((name, v) as a) :: before, ((other, w) as b) :: after when a == b || Bson.same_name name other -> altered (if is_same v w then names else name :: names) before after
  | (name, _) :: ((next, _) :: _ as before), (other, _) :: _ when Bson.same_name next other -> altered (name :: names) before after
  | (name, _) :: _, (other, _) :: ((next, _) :: _ as after) when Bson.same_name name next -> altered (other :: names) before after
  | _ -> List.rev_append (List.rev_map fst before) (List.rev_append (List.rev_map fst after) names)

let touches before after =
  let names = altered [] (Bson.fields before) (Bson.fields after) in
  let is_altered name = List.exists (Bson.same_name name) names in
  fun (spec : spec) ->
    Option.is_some spec.partial || is_altered "_id"
    || List.exists (fun (f : field) -> is_altered f.path.name) (own_fields spec)
    || Option.fold ~none:false ~some:(fun (text : Text_index.t) -> not (text.same before after)) spec.text
    ||
    match Option.map tops_of spec.wildcard with
    | None -> false
    | Some (Some tops) -> List.exists is_altered tops
    | Some None -> Wildcard.differing before after <> ([], [])

(* Where every path has its entries for itself, those of a field that has stayed as it was are not even looked at. *)
let change ?whole (spec : spec) before after =
  match (spec, before, after) with
  | { kind = Wildcard; partial = None; fields = [ _ ]; _ }, Some a, Some b ->
    let a, b = Wildcard.differing a b in
    (entries ?whole spec (Document a), entries ?whole spec (Document b))
  | _ -> let of_doc = Option.fold ~none ~some:(entries ?whole spec) in (of_doc before, of_doc after)

(* ---- one path of an index on [$**] ------------------------------------------------- *)

(* the encoding of a value begins with a 1 or more, and turned around with 255 or less *)
let note path = "\000" ^ path
let first_key = "\001"

(* It is an index of its own to who looks for something there: that of the documents that have this path, by the values they have. A mongod shows it so. *)
let on_path (spec : spec) ~known view =
  let of_wildcard { paths; before; _ } =
    let named = Bson.fields spec.keys and is_long path = known path land Wildcard.long <> 0 in
    let first l = List.filteri (fun n _ -> n < before) l and beyond l = List.filteri (fun n _ -> n > before) l and way = snd (List.nth named before) in
    let field name path = { name; path; down = false; is_place = false } in
    let seen ~at ~arrays ~cut own keys =
      let fields = first spec.fields @ (field path_name (Path.of_name path_name) :: own) @ beyond spec.fields in
      let keys = first named @ ((path_name, Bson.Int 1) :: keys) @ beyond named and is_own (f : field) = List.memq f own in
      ( { spec with fields; keys = Document keys; wildcard = Some { paths; before; part = Some { whole = spec; view; at } } },
        List.map (fun f -> if is_own f then arrays else 0) fields,
        cut || is_long "" )
    in
    match view with
    | Beginning -> Some (seen ~at:[] ~arrays:0 ~cut:false [] [])
    | Values path | Below path ->
      let own = { (field path (Path.unnumbered (Path.parse path))) with down = (List.nth spec.fields before).down } in
      Option.map (fun ({ at; arrays; cut } : Wildcard.place) -> seen ~at ~arrays ~cut [ own ] [ (path, way) ]) (Wildcard.place paths path ~known)
  in
  Option.bind spec.wildcard of_wildcard

let beginning (spec : spec) n doc =
  let value (f : field) =
    match spec.wildcard with
    | Some { part = Some { at = [ path ]; _ }; _ } when f.name == path_name -> Bson.String path
    | _ -> Option.value ~default:Bson.Null (Path.get doc f.name)
  in
  key spec (List.map value (List.filteri (fun at _ -> at < n) spec.fields))
