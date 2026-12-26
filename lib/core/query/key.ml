type field = { name : string; path : Path.t; down : bool; is_place : bool }
type kind = Key_pattern.kind = Ordered | Hashed | Sphere | Plane | Wildcard | Text | Columns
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
  listed : (string * Bson.t) list;
  collation : Collation.t option;
  wildcard : wildcard option;
  columns : Path.t array;
}

and wildcard = { paths : Wildcard.t; before : int; part : part option }
and part = { whole : spec; view : view; at : string list }

(* ---- what an index may be ------------------------------------------------------ *)

(* what [partialFilterExpression] can say: nothing with a no in it *)
let rec is_plain (node : Selector.node) =
  match node with
  | And l | Or l -> List.for_all is_plain l
  | Field (_, (Eq _ | Lt _ | Lte _ | Gt _ | Gte _ | In _ | Collated _ | Exists | Type _ | Place _ | Never)) -> true
  | Field _ | Nor _ | Text _ | Doc _ -> false

(* the names of what it asks, also of what it puts together *)
let rec clauses (v : Bson.t) =
  let one : string * Bson.t -> string list = function
    | (("$and" | "$or" | "$nor") as name), Array l -> name :: List.concat_map clauses l
    | name, _ -> [ name ]
  in
  List.concat_map one (Bson.fields v)

let filter ?collation (v : Bson.t) =
  let names = clauses v in
  List.iter (fun name -> if List.mem name names then Refused.refuse 224 "%s is not allowed in this context" name) [ "$expr"; "$jsonSchema" ];
  let m = Matcher.compile ~vars:{ Vars.none with collation } v in
  Matcher.check_unordered m;
  if Matcher.has_text m then Refused.refuse 2 "$text is not allowed in this context";
  (v, m)

let can_be_partial (v, m) = is_plain (Matcher.node m) && not (List.exists (fun name -> name = "$alwaysTrue" || name = "$alwaysFalse") (clauses v))

(* ---- what is said of places: the version of their index on the earth, or which part of a plane it has ------------ *)

let sphere_version = "2dsphereIndexVersion"
let levels = [ "coarsestIndexedLevel"; "finestIndexedLevel" ]
let number name options = Option.bind (List.assoc_opt name options) Bson.as_float
let bound name default options = Option.value ~default (number name options)
let edges options = (bound "min" (-180.) options, bound "max" 180. options)

let check_number_of (name, v) =
  if List.mem name (sphere_version :: "bits" :: "min" :: "max" :: levels) && not (Num.is_number v) then
    Refused.refuse 14 "The field '%s' must be a number, but got %s" name (Schema.type_name v)

let check_version v =
  let refuse what =
    Refused.refuse 67 "%s geo index version { %s : %s: %s }, only versions: [1,2,3,4] are supported" what sphere_version sphere_version (Message.value v)
  in
  if Num.is_nan v then refuse "Invalid value for" else match Num.whole v with Some n when n >= 1 && n <= 4 -> () | _ -> refuse "unsupported"

let about_places kind options =
  let given names = List.filter (fun (name, _) -> List.mem name names) options in
  match kind with
  | Sphere ->
    let version = Option.value ~default:(Bson.Int 4) (List.assoc_opt sphere_version options) in
    check_version version;
    (Cell.sphere, (sphere_version, version) :: given levels)
  | Plane -> let from, until = edges options in (Cell.plane ~from ~until, given [ "bits"; "min"; "max" ])
  | Ordered | Hashed | Wildcard | Text | Columns -> (Cell.sphere, [])

let check_plane options =
  let from, until = edges options and bits = Option.value ~default:26 (Option.bind (List.assoc_opt "bits" options) Num.nearest_int32) in
  if bits < 1 || bits > 32 then Refused.refuse 72 "bits for hash must be > 0 and <= 32, but %d bits were specified" bits;
  if not (until > from && Float.is_finite (until -. from)) then
    Refused.refuse 72 "region for hash must be valid and have positive area, but [%g, %g] was specified" from until

(* They mean nothing here, but would to a mongod. *)
let check_levels options =
  let exactly name =
    let whole v =
      match Num.to_int64 v with
      | Some n -> Num.clamp n
      | None -> Refused.refuse 2 "Expected field \"%s\" to have a value exactly representable as a 64-bit integer, but found %s: %s" name name (Message.value v)
    in
    Option.map whole (List.assoc_opt name options)
  in
  let is_old = Option.fold ~none:false ~some:(fun version -> version < 3) (exactly sphere_version) in
  let finest = Option.value ~default:(if is_old then 14 else 16) (exactly "finestIndexedLevel") in
  let coarsest = Option.value ~default:(if is_old then 7 else 2) (exactly "coarsestIndexedLevel") in
  if coarsest < 0 then Refused.refuse 16747 "coarsestIndexedLevel must be >= 0";
  if finest > 30 then Refused.refuse 16748 "finestIndexedLevel must be <= 30";
  if finest < coarsest then Refused.refuse 16749 "finestIndexedLevel must be >= coarsestIndexedLevel"

(* ---- the options ------------------------------------------------------------------------------------------------- *)

(* What is said of texts means nothing to an index without any, but it is listed. *)
let about_texts given =
  if List.mem_assoc "weights" given then Refused.refuse 67 "the field 'weights' can only be specified with text indexes";
  List.filter (fun (name, _) -> name = "default_language" || name = "language_override") given

(* What is listed and means nothing here. The version that every index has if it says none would say nothing. *)
let listed : string * Bson.t -> (string * Bson.t) option = function
  | "v", v -> if Num.to_int32 v = Some 1 then Some ("v", Int 1) else None
  | "sparse", v -> if Expr.truthy v then None else Some ("sparse", v)
  | name, v -> if List.mem name [ "originalSpec"; "background"; "storageEngine"; "bucketSize" ] then Some (name, v) else None

let option_names =
  [ "v"; "originalSpec"; "background"; "sparse"; "storageEngine"; "bucketSize"; Wildcard.projection; sphere_version; "bits"; "min"; "max" ]
  @ levels @ Text_index.option_names

(* The one on the _id is always there, and nothing can be said of it, not even that it is not sparse. Only a time series has none. *)
let first = "_id_"
let id_goes_up (keys : Bson.t) = match keys with Document [ ("_id", v) ] -> List.assoc_opt (Bson.as_float v) [ (Some 1., true); (Some (-1.), false) ] | _ -> None
let is_on_id ?(of_series = false) keys = (not of_series) && id_goes_up keys = Some true
let says_nothing (name, _) = List.mem name [ "key"; "name"; "v"; "ns"; "collation" ]

let check_name ?(of_series = false) ~name keys =
  let found = Message.value keys in
  if (not of_series) && id_goes_up keys = Some false then Refused.refuse 2 "The field 'key' for an _id index must be {_id: 1}, but got %s" found;
  if not (is_on_id ~of_series keys) then begin
    if name = "*" then Refused.refuse 2 "The index name '*' is not valid.";
    if name = first then
      Refused.refuse 2 "The index name '_id_' is reserved for the _id index, which must have key pattern {_id: 1}, found key: %s" found
  end;
  if name = "" then Refused.refuse 67 "index name cannot be empty";
  if String.contains name '\000' then Refused.refuse 67 "index name cannot contain NUL bytes"

let no_option = "The option is not valid for an _id index specification"
let no_filter = "Expression not supported in partial index"
let one_date = "TTL indexes are single-field indexes, compound indexes do not support TTL"

let projection keys options = if Columnstore.is_one keys then Columnstore.check keys options else Wildcard.check keys options

let most_fields = 32

let spec ?(unique = false) ?(prepare_unique = false) ?(sparse = false) ?partial ?expire_after ?(options = []) ?(hidden = false) ?collation ?(stored = false)
    ?(of_series = false) ~name keys =
  let refuse_if wrong code why = if wrong && not stored then Refused.refuse code "%s" why in
  let given = Key_pattern.fields keys and says name = List.mem_assoc name options in
  if not stored then Key_pattern.check ~projected:(says Wildcard.projection) given;
  let partial = Option.map (filter ?collation) partial and projection = projection given options in
  List.iter check_number_of options;
  let on_id = is_on_id ~of_series keys and expires = expire_after <> None in
  refuse_if (on_id && (unique || sparse || expires || hidden || partial <> None)) 197 no_option;
  if not stored then check_name ~of_series ~name keys;
  let kinds = List.map Key_pattern.kind given in
  let kind = Option.value ~default:Ordered (List.find_opt (( <> ) Ordered) kinds) in
  let of_paths = kind = Wildcard || kind = Columns and its_name = if kind = Columns then "columnstore" else "wildcard" in
  let no option = Printf.sprintf "Index type '%s' does not support the '%s' option" its_name option in
  refuse_if (of_paths && sparse) 67 (no "sparse");
  refuse_if (of_paths && unique) 67 (no "unique");
  refuse_if (kind = Columns && prepare_unique) 67 (no "prepareUnique");
  refuse_if (kind = Columns && partial <> None) 67 (no "partialFilterExpression");
  let listed = List.filter_map listed options in
  refuse_if (of_paths && List.mem_assoc "v" listed) 67 (Printf.sprintf "Index type '%s' is not allowed with index version v: 1" its_name);
  refuse_if (of_paths && expires) 67 ("cannot make a TTL index :: caused by :: " ^ no "expireAfterSeconds");
  refuse_if (unique && prepare_unique) 67 "cannot create an index with the 'unique' option and the 'prepareUnique' option";
  refuse_if (sparse && partial <> None) 67 "cannot mix \"partialFilterExpression\" and \"sparse\" options";
  refuse_if (not (Option.fold ~none:true ~some:can_be_partial partial)) 67 no_filter;
  let text = if kind = Text then Some (Text_index.make ~stored given ~options) else None in
  let frame, about_places = about_places kind options in
  let without_collation name =
    let refuse c = refuse_if true 67 (Printf.sprintf "Index type '%s' does not support collation: %s" name (Message.value (Collation.to_bson c))) in
    Option.iter refuse collation
  in
  (match kind with Text -> without_collation "text" | Plane -> without_collation "2d" | Ordered | Hashed | Sphere | Wildcard | Columns -> ());
  let fields = match text with Some text -> text.ordinary | None -> if kind = Columns then [] else given in
  (* a term has two, and a path one of its own *)
  refuse_if (List.length fields + (match kind with Text -> 2 | Wildcard -> 1 | _ -> 0) > most_fields) 13103 "too many compound keys";
  let several = match List.map fst given with [ _ ] | [ "_fts"; "_ftsx" ] -> false | _ -> true in
  refuse_if (several && expires) 67 one_date;
  refuse_if (not (Option.fold ~none:true ~some:(fun s -> Float.trunc s >= 0. && s < 2147483648.) expire_after)) 67
    "TTL index 'expireAfterSeconds' must be within the range of a 32-bit integer";
  let field (name, v) =
    let kind = Key_pattern.kind (name, v) in
    { name; path = Path.parse name; down = Option.fold ~none:false ~some:(fun d -> d < 0.) (Bson.as_float v); is_place = kind = Sphere || kind = Plane }
  in
  let wildcard before = let name, _ = List.nth fields before in { paths = Wildcard.make name projection; before; part = None } in
  { name = (if on_id then first else name);
    keys = (match text with Some text -> text.keys | None -> keys);
    kind;
    fields = List.map field fields;
    unique;
    prepare_unique;
    sparse;
    partial;
    expire_after = Option.map Float.trunc expire_after;
    frame;
    text;
    options = (match text with Some text -> text.options | None -> projection @ about_places @ about_texts options);
    hidden;
    listed;
    (* columns have the texts themselves, and are asked by any collation *)
    collation = (if kind = Columns then None else collation);
    wildcard = (if kind = Wildcard then Option.map wildcard (List.find_index Key_pattern.is_wildcard fields) else None);
    columns = (if kind = Columns then Columnstore.paths projection else [||]) }

(* What MongoDB finds only when it begins to build one. *)
let check_build (t : spec) =
  let kinds = List.map Key_pattern.kind (Bson.fields t.keys) in
  let number kind = List.length (List.filter (( = ) kind) kinds) in
  match t.kind with
  | Hashed ->
    if t.unique then Refused.refuse 16764 "Currently hashed indexes cannot guarantee uniqueness. Use a regular index.";
    if number Hashed > 1 then
      Refused.refuse 31303 "A maximum of one index field is allowed to be hashed but found %d for 'key' %s" (number Hashed) (Message.value t.keys)
  | Plane ->
    if number Plane > 1 then Refused.refuse 16800 "can't have 2 geo fields";
    if List.hd kinds <> Plane then Refused.refuse 16801 "2d has to be first in index";
    check_plane t.options
  | Sphere -> check_levels t.options
  | Ordered | Wildcard | Text | Columns -> ()

(* ---- as MongoDB writes it ------------------------------------------------------- *)

(* in which it lists them, whatever the order was in which they were given *)
let order =
  [ "v"; "key"; "name"; "originalSpec"; "background"; "unique"; "hidden"; "partialFilterExpression"; "sparse"; "expireAfterSeconds"; "storageEngine"; "weights";
    "default_language"; "language_override"; "textIndexVersion"; sphere_version; "bits"; "min"; "max"; "bucketSize" ]
  @ levels @ [ "collation"; "prepareUnique"; Wildcard.projection ]

let described names t =
  let flag name on = if on then [ (name, Bson.Bool true) ] else [] and given name = function None -> [] | Some v -> [ (name, v) ] in
  let all =
    t.listed @ t.options
    @ [ ("v", Bson.Int 2); ("key", t.keys); ("name", String t.name) ]
    @ flag "unique" t.unique @ flag "hidden" t.hidden @ flag "sparse" t.sparse @ flag "prepareUnique" t.prepare_unique
    @ given "partialFilterExpression" (Option.map fst t.partial)
    @ given "expireAfterSeconds" (Option.map (fun s -> Bson.Int (int_of_float s)) t.expire_after)
    @ given "collation" (Option.map Collation.to_bson t.collation)
  in
  List.filter_map (fun name -> Option.map (fun v -> (name, v)) (List.assoc_opt name all)) names

let description = described order

let truth d name = Option.fold ~none:false ~some:(fun v -> Expr.truthy v && v <> Bson.Null) (Bson.get d name)

let usual_name keys =
  let one (name, v) = name ^ "_" ^ match (v : Bson.t) with String s -> s | v -> ( match Bson.as_float v with Some f -> Printf.sprintf "%g" f | None -> "") in
  String.concat "_" (List.map one (Bson.fields keys))

(* a decimal is rounded, and all others are cut *)
let seconds v = match ((v : Bson.t), Num.to_long v) with Decimal128 _, Some n -> Some (Int64.to_float n) | _ -> Bson.as_float v

let of_description ?stored ?(of_series = false) d =
  let keys = Option.value ~default:Bson.Null (Bson.get d "key") in
  let name = match Bson.get_string d "name" with Some n -> n | None -> usual_name keys in
  if is_on_id ~of_series keys && not (List.for_all says_nothing (Bson.fields d)) then Refused.refuse 197 "%s" no_option;
  let option (name, v) =
    match name with
    | "background" | "sparse" -> Some (name, Bson.Bool (truth d name))
    | _ -> if List.mem name option_names then Some (name, v) else None
  in
  spec ?stored ~of_series ~name keys ~unique:(truth d "unique") ~prepare_unique:(truth d "prepareUnique") ~sparse:(truth d "sparse")
    ?partial:(Bson.get d "partialFilterExpression")
    ?expire_after:(Option.bind (Bson.get d "expireAfterSeconds") seconds)
    ~options:(List.filter_map option (Bson.fields d))
    ~hidden:(truth d "hidden")
    ?collation:(Option.bind (Bson.get d "collation") Collation.of_bson)

let%fixture up () = Bson.int 1
let%fixture yes = Bson.Bool true
let%fixture name () = "name", Bson.str "n"
let%fixture on path = ("key", Bson.doc [ (path, up ()) ])
let%fixture index fields = of_description (Bson.doc fields)
let%fixture same_text what expected got = Hunt_unit.check_eq what ~show:Fun.id ~expected ~got

let%test_unit "it is listed in one order, however it was said" =
  let listed fields = Message.value (Document (description (index fields))) in
  same_text "what counts, and what means nothing" {|{ v: 2, key: { a: 1 }, name: "n", background: true, hidden: true, sparse: false, expireAfterSeconds: 5 }|}
    (listed
       [ ("expireAfterSeconds", Float 5.9); ("background", up ()); name (); ("sparse", Bool false); ("hidden", yes); on "a"; ("bits", up ()); ("ns", Bson.str "x") ]);
  same_text "an older version" {|{ v: 1, key: { a: 1 }, name: "a_1" }|} (listed [ ("v", Float 1.); on "a"; ("unique", Bool false) ]);
  same_text "of a place" {|{ v: 2, key: { at: "2dsphere" }, name: "at_2dsphere", 2dsphereIndexVersion: 4 }|}
    (listed [ ("key", Bson.doc [ ("at", Bson.str "2dsphere") ]) ])

let%test_unit "a refusal has what was said" =
  let refused why fields = Hunt_unit.check_raises why (function Refused.Refused (_, said) -> said = why | _ -> false) (fun () -> index fields) in
  refused {|The field 'key' for an _id index must be {_id: 1}, but got { _id: -1 }|} [ ("key", Bson.doc [ ("_id", Bson.int (-1)) ]) ];
  refused {|The index name '_id_' is reserved for the _id index, which must have key pattern {_id: 1}, found key: { a: "hashed" }|}
    [ ("key", Bson.doc [ ("a", Bson.str "hashed") ]); ("name", Bson.str "_id_") ];
  refused "Index key contains an illegal field name: field name starts with '$'." [ ("key", Bson.doc [ ("a.$**", Bson.str "text") ]); name () ];
  refused "wildcardProjection paths must exclude all regular index fields, however 'b'is not excluded"
    [ ("key", Bson.doc [ ("$**", up ()); ("b", up ()) ]); ("wildcardProjection", Bson.doc [ ("a", Bson.int 0) ]) ]

(* no mongod can be asked for these: MongoDB had such indexes before 8.0, and only to try them *)
let%fixture columns ?(keys = [ ("$**", Bson.str "columnstore") ]) ?(name = "n") ?(more = []) fields =
  index ((("key", Bson.doc keys) :: ("name", Bson.str name) :: more) @ [ ("wildcardProjection", Bson.doc fields) ])

let%test_unit "and takes nothing that needs entries" =
  let refused code make = Hunt_unit.check_raises (string_of_int code) (function Refused.Refused (c, _) -> c = code | _ -> false) make in
  let town = [ ("town", up ()) ] in
  refused 67 (fun () -> index [ ("key", Bson.doc [ ("$**", Bson.str "columnstore") ]); name () ]);
  List.iter
    (fun (code, fields) -> refused code (fun () -> columns fields))
    [ (9, []); (67, [ ("town", Bson.int 0) ]); (67, [ ("_id", Bson.int 0) ]); (31254, [ ("town", up ()); ("other", Bson.int 0) ]);
      (31249, [ ("at", up ()); ("at.zip", up ()) ]); (67, List.init 1001 (fun n -> (string_of_int n, up ()))) ];
  let store = Bson.str "columnstore" in
  List.iter (fun keys -> refused 67 (fun () -> columns ~keys town)) [ [ ("a", store) ]; [ ("a.$**", store) ]; [ ("$**", store); ("a", up ()) ]; [ ("a", up ()); ("$**", store) ] ];
  List.iter
    (fun option -> refused 67 (fun () -> columns ~more:[ option ] town))
    [ ("unique", yes); ("prepareUnique", yes); ("sparse", yes); ("partialFilterExpression", Bson.doc town); ("expireAfterSeconds", up ()); ("v", up ()) ];
  Hunt_unit.check "but it can be hidden" (columns ~more:[ ("hidden", yes) ] town).hidden

let%test_unit "some mistakes are found when it is made, and not before" =
  let both = index [ ("key", Bson.doc [ ("a", Bson.str "hashed") ]); ("unique", yes) ] in
  Hunt_unit.check_raises "hashed and unique" (function Refused.Refused (16764, _) -> true | _ -> false) (fun () -> check_build both);
  check_build (index [ on "a"; ("unique", yes) ])

let id =
  { name = first; keys = Bson.doc [ ("_id", Int 1) ]; kind = Ordered; fields = [ { name = "_id"; path = Path.parse "_id"; down = false; is_place = false } ];
    unique = false; prepare_unique = false; sparse = false; partial = None; expire_after = None; frame = Cell.sphere; text = None; options = [];
    hidden = false; listed = []; collation = None; wildcard = None; columns = [||] }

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

(* in which it has them in its refusals *)
let order_told =
  let first = [ "v"; "unique"; "prepareUnique"; "hidden"; "key"; "name" ] and last = levels @ [ sphere_version; "originalSpec"; "collation" ] in
  first @ List.filter (fun name -> not (List.mem name first || List.mem name last)) order @ last

let told t = Bson.Document (described order_told t)

let known ?(told = told) ?(filter = Fun.id) t all =
  let paths (t : spec) = Option.map Wildcard.chosen (List.assoc_opt Wildcard.projection t.options) in
  (* the version of an index says how MongoDB has its keys, and the same paths can be written in many ways *)
  let is_compared = function
    | ("v" | "background" | "textIndexVersion" | "2dsphereIndexVersion"), _ -> false
    | "sparse", v -> Expr.truthy v
    | name, _ -> name <> Wildcard.projection && name <> "partialFilterExpression"
  in
  let others t = Bson.Document (List.filter is_compared (description t)) and filter (t : spec) = Option.map (fun (v, _) -> filter v) t.partial in
  let same a b = paths a = paths b && Bson.equal (others a) (others b) && Option.equal Bson.equal (filter a) (filter b) in
  (* two may have the same fields if they hold other documents, refuse others, stand for others or have another order *)
  let alike (a : spec) (b : spec) =
    Bson.equal a.keys b.keys && a.unique = b.unique && a.sparse = b.sparse && paths a = paths b && Collation.same a.collation b.collation
    && Option.equal Bson.equal (filter a) (filter b)
  in
  (* one of a time series has within it what it was asked for as, and there its name stands, too *)
  let asked_as t = List.assoc_opt "originalSpec" (Bson.fields (told t)) in
  let refuse code why o = Refused.refuse code "%s. Requested index: %s, existing index: %s" why (Message.value (told t)) (Message.value (told o)) in
  match List.find_opt (fun (o : spec) -> o.name = t.name) all with
  | _ when String.equal t.name first -> true
  | Some o when same o t -> true
  | Some o when alike o t -> refuse 85 "An equivalent index already exists with the same name but different options" o
  | Some o ->
    refuse 86
      "An existing index has the same name as the requested index. When index names are not specified, they are auto generated and can cause conflicts. Please \
       refer to our documentation"
      o
  | None -> (
    match List.find_opt (alike t) all with
    | Some o when same o { t with name = o.name } && Option.equal Bson.equal (asked_as o) (asked_as t) ->
      Refused.refuse 85 "Index already exists with a different name: %s" o.name
    | Some o -> refuse 85 "An equivalent index already exists with a different name and options" o
    | None ->
      let other = if t.kind = Text then List.find_opt (fun (o : spec) -> o.kind = Text) all else None in
      Option.iter (fun (o : spec) -> Refused.refuse 67 "only one text index per collection allowed, found existing text index \"%s\"" o.name) other;
      false)

let%test_unit "what makes it another one" =
  let answer ?filter ?(there = []) more =
    match known ?filter (index (on "a" :: (name ()) :: more)) [ index (on "a" :: (name ()) :: there) ] with
    | true -> "there"
    | false -> "new"
    | exception Refused.Refused (code, _) -> string_of_int code
  in
  let is what expected got = same_text what expected got in
  is "itself" "there" (answer []);
  is "nothing that means nothing" "there" (answer [ ("v", up ()); ("background", yes); ("sparse", Bool false); ("unique", Bool false) ]);
  is "but what a mongod keeps of it" "85" (answer [ ("bucketSize", up ()) ]);
  is "whether it is seen" "85" (answer [ ("hidden", yes) ]);
  is "what it refuses" "86" (answer [ ("unique", yes) ]);
  let filter v = ("partialFilterExpression", Bson.doc [ ("a", v) ]) in
  let equal = Bson.doc [ ("$eq", up ()) ] in
  is "what it holds, by its words" "86" (answer [ filter (up ()) ] ~there:[ filter equal ]);
  let first _ (v : Bson.t) = match v with Document [ (_, Document [ ("$eq", v) ]) ] | Document [ (_, v) ] -> v | v -> v in
  is "or by what they say" "there" (answer [ filter (up ()) ] ~there:[ filter equal ] ~filter:(first ()));
  is "which can be another thing" "86" (answer [ filter (Bson.int 2) ] ~there:[ filter equal ] ~filter:(first ()))

let%test_unit "two of them can have other fields" =
  let one = columns [ ("a", up ()); ("b", up ()) ] in
  let is_known t = match known t [ one ] with known -> string_of_bool known | exception Refused.Refused (code, _) -> string_of_int code in
  same_text "the same" "true" (is_known (columns [ ("b", yes); ("a", up ()) ]));
  same_text "others by this name" "86" (is_known (columns [ ("a", up ()) ]));
  same_text "or by another one" "false" (is_known (columns ~name:"m" [ ("a", up ()) ]));
  same_text "the same by another one" "85" (is_known (columns ~name:"m" [ ("a", up ()); ("b", up ()) ]))

let most = 64

let check_number ~of_ ~before more =
  let one_too_many = List.nth_opt more (max 0 (most - before)) in
  Option.iter (fun (t : spec) -> Refused.refuse 67 "add index fails, too many indexes for %s key:%s" of_ (Message.value t.keys)) one_too_many

(* ---- what it has for a document --------------------------------------------------- *)

let arrays (spec : spec) doc =
  let of_field (f : field) = Path.arrays f.path doc in
  if List.for_all (fun f -> of_field f = 0) spec.fields then [] else List.map of_field spec.fields

let parallel other first = Refused.refuse 171 "cannot index parallel arrays [%s] [%s]" other first

let check_hashed (spec : spec) doc =
  let rec to_array path = function name :: more when Path.arrays (Path.parse path) doc = 0 -> to_array (path ^ "." ^ name) more | _ -> path in
  let check (f : field) =
    if Path.arrays f.path doc <> 0 then
      let path = match String.split_on_char '.' f.name with first :: more -> to_array first more | [] -> f.name in
      Refused.refuse 16766 "Error: hashed indexes do not currently support array values. Found array at path: %s" path
  in
  List.iter check spec.fields

let placed (spec : spec) = List.map (fun (f : field) -> (f.path, f.is_place)) spec.fields

(* the ordinary fields of a text index, those before the texts and those after them *)
let around_texts (spec : spec) (text : Text_index.t) doc =
  let value (f : field) =
    if Path.arrays f.path doc <> 0 then Refused.refuse 201 "Field '%s' of text index contains an array in document: %s" f.name (Message.value doc);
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
  | { kind = Wildcard | Columns; _ } -> []
  | { kind = Text; _ } when not (guards spec) -> []
  | { partial = Some (_, m); _ } when not (Matcher.matches m doc) -> []
  | { text = Some text; _ } -> of_terms spec text doc
  | { kind = Sphere | Plane; frame; _ } -> Placed.tuples frame (placed spec) doc
  | { sparse; fields; kind; _ } ->
    if kind = Hashed then check_hashed spec doc;
    Path.tuples ~sparse ~parallel (List.map (fun (f : field) -> f.path) fields) doc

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

(* nothing of the system is in these *)
let%fixture numbers () =
  let seed = ref 1 in
  fun least most ->
    seed := ((!seed * 1103515245) + 12345) land 0x3fffffff;
    least +. ((most -. least) *. float_of_int !seed /. 0x1p30)

let%fixture digest parts = Digest.to_hex (Digest.string (String.concat " " parts))
let%fixture equal what expected got = Hunt_unit.check_eq what ~show:Fun.id ~expected ~got

let%test_unit "the keys of places [budget 250ms: places by chance]" =
  let number = numbers () in
  let on_earth () = (number (-180.) 180., number (-90.) 90.) in
  let near (x, y) = (Float.max (-180.) (Float.min 180. (x +. number (-2.) 2.)), Float.max (-90.) (Float.min 90. (y +. number (-2.) 2.))) in
  let pair (x, y) = Bson.(array [ float x; float y ]) in
  let shape kind coordinates = Bson.(doc [ ("type", str kind); ("coordinates", coordinates) ]) in
  let line () = let at = on_earth () in shape "LineString" (Bson.array (List.init 5 (fun _ -> pair (near at)))) in
  let triangle () = let at = on_earth () in let a = pair (near at) in shape "Polygon" Bson.(array [ array [ a; pair (near at); pair (near at); a ] ]) in
  let keys kind make n =
    let spec = of_description Bson.(doc [ ("name", str "p"); ("key", doc [ ("p", str kind) ]) ]) in
    digest (List.concat (List.init n (fun _ -> (entries spec (Bson.doc [ ("p", make ()) ])).keys)))
  in
  let point () = pair (on_earth ()) in
  equal "on the sphere" "2c464746ffb37f4fdbcd0937877cd782" (keys "2dsphere" point 20_000);
  equal "on the plane" "8684f629a509f21044a623092588a84c" (keys "2d" point 20_000);
  equal "of lines" "f9c3939c6b97926fc93060ca1ccdadc6" (keys "2dsphere" line 1000);
  equal "of polygons" "5194369c7bf467a51c19b78a24f28415" (keys "2dsphere" triangle 1000)

let%test_unit "what it cannot have of a document is told" =
  let l = Bson.array and i = Bson.int in
  let below = Bson.doc [ ("e", l [ i 1 ]); ("f", l [ i 2 ]) ] and other = Bson.doc [ ("0", i 5) ] in
  let doc = Bson.doc [ ("_id", i 1); ("a", l [ i 1; i 2 ]); ("b", l [ i 3 ]); ("d", below); ("n", l [ i 4; other ]); ("t", Bson.str "x") ] in
  let refused why keys =
    let spec = index [ ("key", Bson.doc keys) ] in
    Hunt_unit.check_raises why (function Refused.Refused (_, said) -> said = why | _ -> false) (fun () -> entries spec doc)
  in
  refused "cannot index parallel arrays [b] [a]" [ ("a", up ()); ("t", up ()); ("b", up ()); ("d.e", up ()) ];
  refused "cannot index parallel arrays [f] [e]" [ ("d.e", up ()); ("d.f", up ()) ];
  let hashed = "Error: hashed indexes do not currently support array values. Found array at path: " in
  refused (hashed ^ "d.e") [ ("t", up ()); ("d.e.x.y", Bson.str "hashed") ];
  refused (hashed ^ "a") [ ("a", up ()); ("t", Bson.str "hashed") ];
  refused
    "Ambiguous field name found in array (do not use numeric field names in embedded elements in an array), field: '0' for array: { 0: 4, 1: { 0: 5 } }"
    [ ("n.0", up ()) ];
  let all = {|{ _id: 1, a: [ 1, 2 ], b: [ 3 ], d: { e: [ 1 ], f: [ 2 ] }, n: [ 4, { 0: 5 } ], t: "x" }|} in
  refused (Printf.sprintf {|Can't extract geo keys: %s  geo element must be an array or object: t: "x"|} all) [ ("t", Bson.str "2dsphere") ];
  refused (Printf.sprintf "geo field only has 1 element :: caused by :: %s" all) [ ("b", Bson.str "2d") ]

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
  let own = List.map (fun (f : field) -> f.name) (own_fields spec) in
  let texts = Option.fold ~none:(Some []) ~some:(fun (text : Text_index.t) -> text.reads) spec.text in
  let filter = Option.fold ~none:(Some []) ~some:(fun (_, filter) -> Matcher.paths filter) spec.partial in
  let paths = Option.fold ~none:(Some []) ~some:tops_of spec.wildcard and columns = List.map Path.to_string (Array.to_list spec.columns) in
  match (texts, filter, paths) with Some texts, Some filter, Some paths -> Some (own @ texts @ filter @ paths @ columns) | _ -> None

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
    || (spec.kind = Columns && Array.exists (fun (path : Path.t) -> is_altered path.name) spec.columns)
    || Option.fold ~none:false ~some:(fun (text : Text_index.t) -> not (text.same before after)) spec.text
    ||
    match Option.map tops_of spec.wildcard with
    | None -> false
    | Some (Some tops) -> List.exists is_altered tops
    | Some None -> Wildcard.differing before after <> ([], [])

let%test_unit "an index of columns names its fields" =
  let spec = columns [ ("town", up ()); ("at", Bson.doc [ ("lng", up ()); ("lat", up ()) ]); ("at.zip", up ()); ("_id", up ()) ] in
  let paths = List.map Path.to_string (Array.to_list spec.columns) in
  same_text "one by one, in some order" "_id at.lat at.lng at.zip town" (String.concat " " paths);
  Hunt_unit.check "and reads nothing else" (reads spec = Some paths);
  same_text "as it is listed" {|{ v: 2, key: { $**: "columnstore" }, name: "n", wildcardProjection: { town: 1, _id: 0 } }|}
    (Message.value (Document (description (columns [ ("town", up ()); ("_id", Bson.int 0) ]))));
  Hunt_unit.check "it has no entries" (entries spec (Bson.doc [ ("town", Bson.str "x") ]) = none);
  let fields = [ ("_id", up ()); ("town", Bson.str "x"); ("other", up ()); ("at", Bson.doc [ ("lng", up ()) ]) ] in
  let is_for what expected name v =
    let after = List.map (fun (its, was) -> (its, if its = name then v else was)) fields in
    Hunt_unit.check what (touches (Document fields) (Document after) spec = expected)
  in
  is_for "a change of one of them" true "town" (Bson.str "y");
  is_for "or of what is in one" true "at" (Bson.doc [ ("lng", Bson.int 2) ]);
  is_for "and no other one" false "other" (Bson.int 2)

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
      let fields = first spec.fields @ (field path_name (Path.of_names [ path_name ]) :: own) @ beyond spec.fields in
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
