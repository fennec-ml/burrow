(* What the JavaScript of this package calls. Documents, selectors and options come and go as JavaScript's values, and what is
   refused is thrown as its errors. Whatever else is given back is only to be handed in again. *)

open Js

let one f = any (fun a -> try f a with e -> Error.throw e)
let two f = any (fun a b -> try f a b with e -> Error.throw e)
let three f = any (fun a b c -> try f a b c with e -> Error.throw e)
let four f = any (fun a b c d -> try f a b c d with e -> Error.throw e)
let five f = any (fun a b c d e -> try f a b c d e with e -> Error.throw e)

let list f l =
  let a = array [||] in
  List.iter (fun x -> push a (f x)) l;
  a

let value v big = Value.to_js ~big:(to_bool big) v
let values big docs = list (Value.to_js ~big:(to_bool big)) docs
let id_of doc = any (Option.value ~default:Bson.Null (Bson.get doc "_id"))

(* ---- writing ------------------------------------------------------------------------------- *)

let with_id new_id doc =
  match Bson.get doc "_id" with
  | Some _ -> doc
  | None -> Bson.Document (("_id", Value.of_js (call new_id [||])) :: Bson.fields doc)

let insert c doc new_id =
  let doc = with_id new_id (Value.document doc) in
  ignore (Lists.write c (fun data -> Minimongo.insert data doc));
  id_of doc

(* The first document as it was and as it is, for who asks for it. *)
let outcome ?upserted changed =
  let first f = match changed with [] -> null | pair :: _ -> any (f pair) in
  obj
    [| ("matched", int (if upserted = None then List.length changed else 0));
       ("modified", int (List.length (List.filter (function Some was, is -> was != is | None, _ -> false) changed)));
       ("upserted", match upserted with Some doc -> id_of doc | None -> undefined);
       ("was", first (function Some was, _ -> any was | None, _ -> null));
       ("is", first (fun (_, is) -> any is)) |]

let modify c selector change options new_id =
  Choices.(only change) options;
  let q = Choices.query selector options and change = Value.of_js change and filters = Choices.filters options in
  let upsert = Choices.flag options "upsert" and selected = lazy (Query.Matcher.compile q.selector) in
  if upsert then Query.Modifier.check_upsert (Lazy.force selected);
  match Lists.write c (fun data -> Minimongo.modify data ?filters q change) with
  | [] when upsert ->
    let doc = with_id new_id Query.Modifier.(insert (compile ?filters change) (Lazy.force selected)) in
    ignore (Lists.write c (fun data -> Minimongo.insert data doc));
    outcome ~upserted:doc [ (None, doc) ]
  | changed -> outcome changed

let take c selector options =
  Choices.(only take) options;
  let taken = Lists.write c (fun data -> Minimongo.take data (Choices.query selector options)) in
  obj [| ("count", int (List.length taken)); ("was", match taken with [] -> null | doc :: _ -> any doc) |]

(* ---- reading ---------------------------------------------------------------------------------- *)

let cursor c selector options =
  Choices.(only find) options;
  any (Minimongo.of_query (Lists.data c) (Choices.query selector options))

let show doc selector options big = value (Observer.project (Observer.query (Choices.query selector options)) doc) big
let fetch cursor big = values big (Minimongo.fetch cursor)

let how_many cursor =
  let { Observer.skip; limit; _ } = Minimongo.query cursor in
  let n = max 0 (Minimongo.count cursor - skip) in
  int (if limit = 0 then n else min n limit)

let distinct c key selector big =
  values big (Minimongo.distinct (Lists.data c) ~key:(to_text key) ~selector:(Value.selector selector) ())

(* [other] knows the collections by name. A pipeline can write to every one that it can read. *)
let aggregate c stages other big =
  let seen = ref [ c ] in
  let find name =
    let c = own (call other [| text name |]) in
    if not (List.memq c !seen) then seen := c :: !seen;
    Lists.data c
  in
  let docs = match Minimongo.aggregate ~others:find (Lists.data c) (Choices.documents stages) with docs -> Ok docs | exception e -> Error e in
  List.iter Lists.let_know !seen;
  match docs with Ok docs -> values big docs | Error e -> raise e

(* ---- indexes and rules --------------------------------------------------------------------------- *)

let id_index = Bson.doc [ ("v", Int 2); ("key", Bson.doc [ ("_id", Int 1) ]); ("name", String "_id_") ]

let create_index c keys options =
  Choices.only [ "name"; "unique"; "sparse"; "partialFilterExpression"; "expireAfterSeconds"; "2dsphereIndexVersion"; "bits"; "min"; "max" ] options;
  let keys = if is keys "string" || is_array keys then Choices.sort keys else Value.document keys in
  let spec = Query.Key.of_description (Document (("key", keys) :: Bson.fields (Choices.shape options))) in
  Minimongo.ensure_index (Lists.data c) ~name:spec.name ~keys:spec.keys ~unique:spec.unique ~sparse:spec.sparse
    ?partial:(Option.map fst spec.partial) ?expire_after:spec.expire_after ~options:spec.options;
  text spec.name

let drop_index c name =
  if String.equal (to_text name) "_id_" then Refused.refuse 72 "cannot drop _id index";
  Minimongo.drop_index (Lists.data c) ~name:(to_text name);
  undefined

let indexes c =
  values undefined (id_index :: List.map (fun spec -> Bson.Document (Query.Key.description spec)) (Minimongo.indexes (Lists.data c)))

let set_validator c v = Minimongo.set_validator (Lists.data c) (if nothing v then None else Some (Value.document v)); undefined

(* ---- live lists ------------------------------------------------------------------------------------ *)

let follow c cursor listener =
  let shown (row : Lists.row) = any row.shown and id (row : Lists.row) = id_of row.doc in
  let next = function Some row -> id row | None -> null in
  let tell name values = ignore (meth listener name values) in
  let listener : Lists.listener =
    { added = (fun row i ~before -> tell "added" [| shown row; id row; int i; next before |]);
      changed = (fun now ~was i -> tell "changed" [| shown now; id now; shown was; int i |]);
      moved = (fun row i j ~before -> tell "moved" [| shown row; id row; int i; int j; next before |]);
      removed = (fun row i -> tell "removed" [| shown row; id row; int i |]);
      settled = (fun () -> tell "settled" [||]) }
  in
  any (Lists.follow c cursor listener)

let stop c l = Lists.stop c l; undefined

(* The fields that changed, and those that are gone as undefined. *)
let difference now was big =
  let set, gone = Query.Diff.diff_fields ~old_doc:was ~new_doc:now in
  let o = value (Bson.Document set) big in
  List.iter (fun name -> Js.set o (text name) undefined) gone;
  o

(* ---- without a collection --------------------------------------------------------------------------- *)

let matcher selector =
  let m = Query.Matcher.compile (Value.selector selector) in
  let part = Value.part (Query.Matcher.fields m) in
  one (fun doc -> bool (Query.Matcher.matches m (part doc)))

(* what [$] stands for in a document, by the [selector] among the options *)
let position options =
  match Choices.given options "selector" with
  | v when nothing v -> fun _ -> None
  | v -> Query.Matcher.(position (compile (Value.selector v)))

let updater change options =
  Choices.only [ "arrayFilters"; "selector"; "useBigInt64" ] options;
  let change = Query.Modifier.compile ?filters:(Choices.filters options) (Value.of_js change) and position = position options in
  one (fun doc ->
      let doc = Value.document doc in
      value (Query.Modifier.apply ?position:(position doc) change doc) (Choices.given options "useBigInt64"))

let projector projection options =
  Choices.only [ "selector"; "useBigInt64" ] options;
  let projection = Query.Projection.compile (Choices.shape projection) and position = position options in
  one (fun doc ->
      let doc = Value.document doc in
      value (Query.Projection.apply ?position:(position doc) projection doc) (Choices.given options "useBigInt64"))

(* The given objects themselves, in their new order. *)
let sort docs order limit =
  let order = Query.Sorter.of_find (Choices.sort order) and docs = to_list docs in
  let top (path, _) = List.hd (String.split_on_char '.' path) in
  let keys = Value.part (Some (List.map top (Query.Sorter.fields order))) in
  let docs = if Query.Sorter.backwards order then List.rev docs else docs in
  of_list (Query.Sorter.sort_by ?limit:(if nothing limit then None else Some (to_int limit)) order keys (List.to_seq docs))

let aggregate_documents docs stages collections big =
  let stages = Choices.documents stages in
  let read name =
    let all = lazy (Choices.documents (Choices.given collections name)) in
    fun selector -> List.to_seq (List.filter Query.Matcher.(matches (compile selector)) (Lazy.force all))
  in
  let pipeline = Query.Aggregate.compile stages in
  let part = Value.ordered_part (Query.Aggregate.fields pipeline) in
  values big (Query.Aggregate.run ~read pipeline (Seq.map part (List.to_seq (to_list docs))))

let compare_values a b = int (Bson.compare (Value.of_js a) (Value.of_js b))
let clone v = if is v "object" then Value.to_js ~big:true (Value.of_js v) else v

(* ---- EJSON: its form is known here, its text to JavaScript's own JSON --------------------------------- *)

let rec of_json : Json.t -> Js.t = function
  | Null -> null
  | Bool b -> bool b
  | Number f -> float f
  | String s -> text s
  | List l -> list of_json l
  | Obj fields -> Value.object_of of_json fields

let rec to_json v : Json.t =
  match type_of v with
  | "string" -> String (to_text v)
  | "number" -> Number (to_float v)
  | "boolean" -> Bool (to_bool v)
  | "object" when same v null -> Null
  | "object" when is_array v -> List (List.map to_json (to_list v))
  | "object" -> Obj (List.map (fun name -> (to_text name, to_json (get v name))) (to_list (keys v)))
  | kind -> Refused.refuse 2 "a %s is no JSON" kind

let to_ejson v relaxed = of_json ((if to_bool relaxed then Ejson.to_relaxed_json else Ejson.to_json) (Value.of_js v))
let of_ejson v big = value (Ejson.of_json (to_json v)) big

(* ---- all of it ------------------------------------------------------------------------------------------- *)

external category : string -> (int * int) list option = "burrow_category"

let () =
  Query.Calendar.now := (fun () -> Int64.of_float (to_float (meth (expr "Date") "now" [||])));
  Query.Calendar.zones := Zone.find;
  Query.Pattern.categories := category;
  Array.iter
    (fun (name, f) -> set (expr "jsoo_exports") (text name) f)
    [| ("classes", Value.classes);
       ("collection", one (fun _ -> any (Lists.create ())));
       ("insert", three insert);
       ("modify", five modify);
       ("take", three take);
       ("cursor", three cursor);
       ("fetch", two fetch);
       ("found", one (fun cursor -> of_list (Minimongo.fetch cursor)));
       ("value", two value);
       ("show", four show);
       ("count", one how_many);
       ("distinct", four distinct);
       ("aggregate", four aggregate);
       ("createIndex", three create_index);
       ("dropIndex", two drop_index);
       ("indexes", one indexes);
       ("setValidator", two set_validator);
       ("follow", three follow);
       ("stop", two stop);
       ("difference", three difference);
       ("start", one (fun c -> any (Lists.start c)));
       ("commit", two (fun c t -> Lists.commit c t; undefined));
       ("rollBack", two (fun c t -> Lists.roll_back c t; undefined));
       ("only", two (fun known options -> Choices.only (List.map to_text (to_list known)) options; undefined));
       ("matcher", one matcher);
       ("updater", two updater);
       ("projector", two projector);
       ("sort", three sort);
       ("aggregateDocuments", four aggregate_documents);
       ("compare", two compare_values);
       ("clone", one clone);
       ("toEjson", two to_ejson);
       ("ofEjson", two of_ejson);
       ("randomId", one (fun _ -> text (Query.Id.random_id ())));
       ("objectId", one (fun _ -> text (Query.Id.object_id ()))) |]
