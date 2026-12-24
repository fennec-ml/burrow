open Query

let no fmt = Refused.refuse 72 fmt

(* [added]: the measurements that are new in it, if that is all *)
let put (t : Write.t) (w : Write.work) c ?before ?added (bucket : Bucket.t) what =
  let doc = Bucket.document bucket and key = Index.id bucket.id in
  Catalog.claim w c key;
  let rows = Option.map (fun added -> lazy (Measured.of_new ~id:bucket.id bucket.meta added)) added in
  let encoded = Codec.encode doc in
  let entries = Entries.of_change w c ~check:false ~id:key ?before ~after:(doc, Lazy.from_val encoded) ?rows () in
  Store.put w.txn (Write.records t w c) key encoded;
  Entries.write t.catalog w c ~id:key entries;
  if Write.is_logged t c then Write.log t w c ~id:bucket.id (what encoded);
  Catalog.changed w c (Live.written ~after:doc)

(* ---- new measurements ------------------------------------------------------------------------------------- *)

let few = 4

(* The newest is the one that others were put into lately. Those of [5] and [5.0] are not the same. *)
let with_room w c series meta (m : Bucket.measurement) =
  Catalog.put_down w ~only:(fun index -> not index.of_rows);
  let newest = Sorter.compile (Bson.doc [ ("_id", Bson.int (-1)) ]) in
  let q = { (Unpacked.all ~order:newest (Bucket_query.around series meta m.time)) with limit = few } in
  let takes_it raw =
    let doc = Raw.decode raw in
    let bucket = Bucket.of_document doc in
    if Option.equal Bson.same bucket.meta meta && Bucket.takes series bucket m then Some (doc, bucket) else None
  in
  Seq.find_map takes_it (Seq.concat_map List.to_seq (Reader.found w c q))

let by_time (a : Bucket.measurement) (b : Bucket.measurement) = Int64.compare a.time b.time

(* as many as there is room for, and gives back the others *)
let fill t w c series ?before (bucket : Bucket.t) measurements =
  let filled, rest = Bucket.fill series bucket measurements in
  let taken = List.filteri (fun i _ -> i < filled.count - bucket.count) measurements in
  if taken <> [] then put t w c ?before ~added:taken filled (fun _ -> Measured (Codec.encode (Bucket.rows bucket.meta taken)));
  rest

let there (w : Write.work) c key = Option.bind (Catalog.table w c) (fun records -> Store.find w.txn records key)

(* A bucket that is there would be lost with all that is in it, so nobody has to rely on ids that are made by chance. *)
let rec begun w c series meta time =
  let id = Bucket.new_id (Bucket.rounded series time) in
  if there w c (Index.id id) = None then Bucket.begun ~id meta else begun w c series meta time

(* all with this meta *)
let rec put_all t w c series meta = function
  | [] -> ()
  | (first : Bucket.measurement) :: _ as measurements ->
    let before, bucket =
      match with_room w c series meta first with
      | Some (doc, bucket) -> (Some doc, bucket)
      | None -> (None, begun w c series meta first.time)
    in
    put_all t w c series meta (fill t w c series ?before bucket measurements)

let rec meets_array (v : Bson.t) path =
  match (v, path) with
  | Array _, _ -> true
  | Document _, name :: path -> Option.fold ~none:false ~some:(fun v -> meets_array v path) (Bson.get v name)
  | _ -> false

let refuse_array () = Refused.refuse 5930501 "Indexed measurement field contains an array value"

(* where a value is a key as a whole: a place can be an array of two numbers *)
let own_fields series (spec : Key.spec) =
  let own (f : Key.field) = match Bucket_query.field series f.name with Own path when not f.is_place -> Some path | Own _ | Meta _ | Time -> None in
  List.filter_map own spec.fields

let refuse_arrays w c series spec =
  let rec places above = function [] -> [] | name :: path -> let here = above ^ name in here :: places (here ^ ".") path in
  let is_array place = Bson.doc [ (place, Bson.doc [ ("$type", Bson.str "array") ]) ] in
  let selector path = Bson.doc [ ("$or", Bson.array (List.map is_array (places "" (String.split_on_char '.' path)))) ] in
  List.iter (fun path -> if Reader.count w c ~most:1 (Matcher.compile (selector path)) > 0 then refuse_array ()) (own_fields series spec)

let indexed series (c : Catalog.collection) = List.concat_map (fun (i : Catalog.index) -> List.map (String.split_on_char '.') (own_fields series i.shown)) c.indexes
let check_arrays indexed (m : Bucket.measurement) = if List.exists (meets_array (Document m.fields)) indexed then refuse_array ()

let most_late = 20_000

type group = { meta : Bson.t option; mutable measurements : Bucket.measurement list }

(* What the indexes do not take is refused at once, and not when it is late: of a measurement that can only be a place, and all else is up to the meta. *)
let waiting t (w : Write.work) (c : Catalog.collection) series : Catalog.late =
  let groups = Hashtbl.create 16 and count = ref 0 in
  let indexed = indexed series c and of_places = List.filter (fun (i : Catalog.index) -> i.of_rows && i.spec.kind = Sphere) c.indexes in
  let try_ doc = List.iter (fun (i : Catalog.index) -> ignore (Index.entries i.spec doc)) c.indexes in
  let enter doc =
    let m = Bucket.measurement series doc and meta = Bucket.meta_of series doc in
    check_arrays indexed m;
    if of_places <> [] then begin
      let row = Bson.Document m.fields in
      List.iter (fun (i : Catalog.index) -> Measured.check_places i.spec row) of_places
    end;
    let key = Codec.encode (Document (Option.to_list (Option.map (fun meta -> ("", meta)) meta))) in
    (match Hashtbl.find_opt groups key with
     | Some group -> group.measurements <- m :: group.measurements
     | None ->
       try_ (Bucket.document (Bucket.begun ~id:(Bucket.first_id m.time) meta));
       Hashtbl.add groups key { meta; measurements = [ m ] });
    incr count
  in
  let pack () =
    let all = Hashtbl.fold (fun key group all -> (key, group) :: all) groups [] in
    Hashtbl.reset groups;
    count := 0;
    let in_order = List.sort (fun (a, _) (b, _) -> String.compare a b) all in
    List.iter (fun (_, { meta; measurements }) -> put_all t w c series meta (List.stable_sort by_time (List.rev measurements))) in_order
  in
  { enter = (fun doc -> enter doc; if !count >= most_late then pack ()); pack }

let insert t (w : Write.work) c series doc =
  let late =
    match List.assq_opt c w.late with
    | Some late -> late
    | None ->
      let late = waiting t w c series in
      w.late <- (c, late) :: w.late;
      late
  in
  late.enter (if w.verbatim then doc else Calendar.stamp doc);
  Option.value ~default:Bson.Null (Bson.get doc "_id")

(* ---- buckets that change ------------------------------------------------------------------------------------ *)

let buckets w c q =
  Catalog.settle w;
  List.concat (List.of_seq (Seq.map (List.map Raw.key) (Reader.found w c q)))

(* and how many measurements are gone with it *)
let delete t w c bucket =
  let found = Write.found bucket in
  Write.delete t w c found;
  Bucket.count_in found.doc

(* It keeps its id, so that what is copied twice is there once. *)
let insert_raw t w c series doc =
  let { Raw_bucket.id; meta; measurements } = Raw_bucket.read series doc in
  let measurements = List.stable_sort by_time (List.map (Bucket.measurement series) measurements) in
  List.iter (check_arrays (indexed series c)) measurements;
  if there w c (Index.id id) <> None then Key.duplicate Key.id [ Option.get (Bson.get doc "_id") ];
  put_all t w c series meta (fill t w c series (Bucket.begun ~id meta) measurements)

(* only these are left *)
let keep t w c series raw = function
  | [] -> ignore (delete t w c raw)
  | kept ->
    let before = Raw.decode raw in
    let bucket = Bucket.of_document before in
    let left = Bucket.add (Bucket.begun ~id:bucket.id bucket.meta) (List.map (Bucket.measurement series) kept) in
    put t w c ~before left (fun encoded -> Replaced encoded)

let remove_all t w c series selector =
  let asked = Unpacked.ask series (Unpacked.all selector) in
  let from n key =
    Catalog.keep_pace w;
    match there w c key with
    | None -> n
    | Some raw when Unpacked.is_sure asked raw -> n + delete t w c raw
    | Some raw -> (
      let all = Unpacked.documents w series raw in
      match List.partition (Matcher.matches selector) all with
      | [], _ -> n
      | gone, kept -> keep t w c series raw kept; n + List.length gone)
  in
  List.fold_left from 0 (buckets w c (Unpacked.of_buckets asked))

let remove_one t w c series selector =
  let from key =
    Option.bind (there w c key) (fun raw ->
        let rec without before = function
          | [] -> None
          | doc :: rest when Matcher.matches selector doc -> keep t w c series raw (List.rev_append before rest); Some doc
          | doc :: rest -> without (doc :: before) rest
        in
        without [] (Unpacked.documents w series raw))
  in
  List.find_map from (buckets w c (Unpacked.of_buckets (Unpacked.ask series (Unpacked.all selector))))

let remove t w c series ~multi selector =
  if multi then remove_all t w c series selector else Option.fold ~none:0 ~some:(fun _ -> 1) (remove_one t w c series selector)

let at_a_time = 100

let expire t w c series ~before ?of_these () =
  let gone = buckets w c { (Unpacked.all (Bucket_query.past series before (Option.map Matcher.compile of_these))) with limit = at_a_time } in
  (List.fold_left (fun n key -> n + delete t w c (Option.get (there w c key))) 0 gone, List.compare_length_with gone at_a_time < 0)

(* ---- updates, which can only be about the meta --------------------------------------------------------------- *)

let rec uses name : Bson.t -> bool = function
  | Document fields -> List.exists (fun (key, v) -> key = name || (List.mem key [ "$and"; "$or"; "$nor" ] && uses name v)) fields
  | Array l -> List.exists (uses name) l
  | _ -> false

let refuse_other_fields meta selector matcher =
  let refuse_use name = if uses name selector then no "Cannot use %s when performing an update or delete on a time-series collection" name in
  List.iter refuse_use [ "$expr"; "$where" ];
  match Matcher.fields matcher with
  | Some fields when List.for_all (String.equal meta) fields -> ()
  | _ -> no "Cannot perform an update or delete on a time-series collection when querying on a field that is not the metaField '%s'" meta

let refuse_other_changes meta (change : Bson.t) =
  let is_other path = Path.top path <> meta in
  let changes_other = function
    | "$rename", Bson.Document names -> List.exists (fun (from, into) -> is_other from || match into with Bson.String into -> is_other into | _ -> false) names
    | _, Bson.Document fields -> List.exists (fun (path, _) -> is_other path) fields
    | _ -> false
  in
  match change with
  | Document (((name, _) :: _) as operators) when Bson.is_operator_key name ->
    if List.exists changes_other operators then no "Cannot perform an update on a time-series collection which updates a field that is not the metaField '%s'" meta
  | Document _ -> no "Cannot perform an update on a time-series collection using a replacement document"
  | _ -> no "Cannot perform an update on a time-series collection using a pipeline update"

let refuse_single () = no "Cannot perform a non-multi update on a time-series collection"

let update t w c (series : Kind.series) ~multi ~upsert ?filters ~vars selector change : Write.updated =
  if not multi then refuse_single ();
  if upsert then no "Cannot perform an upsert on a time-series collection";
  let meta = match series.meta with Some meta -> meta | None -> no "Cannot perform an update on a time-series collection that does not have a metaField" in
  let matcher = Matcher.compile ~vars selector in
  refuse_other_fields meta selector matcher;
  refuse_other_changes meta change;
  let change = Modifier.compile ~vars ?filters change in
  let with_new_meta (done_ : Write.updated) key =
    Catalog.keep_pace w;
    let before = Raw.decode (Option.get (there w c key)) in
    let bucket = Bucket.of_document before in
    let doc = Bson.Document (Option.to_list (Option.map (fun v -> (meta, v)) bucket.meta)) in
    if not (Matcher.matches matcher doc) then done_
    else
      let after = Modifier.apply ?position:(if Modifier.positional change then Matcher.position matcher doc else None) change doc in
      let is_other = after != doc in
      if is_other then put t w c ~before { bucket with meta = Bson.get after meta } (fun encoded -> Replaced encoded);
      { done_ with matched = done_.matched + bucket.count; modified = (done_.modified + if is_other then bucket.count else 0) }
  in
  List.fold_left with_new_meta { matched = 0; modified = 0; upserted = None } (buckets w c (Unpacked.of_buckets (Unpacked.ask series (Unpacked.all matcher))))

let find_and_modify t w c series (q : Observer.query) what =
  if Unpacked.is_sorted q then no "Cannot perform a findAndModify with a query and sort on a time-series collection.";
  match what with
  | `Update _ -> refuse_single ()
  | `Remove -> let gone = remove_one t w c series q.selector in let n = if gone = None then 0 else 1 in (gone, None, { Write.matched = n; modified = n; upserted = None })
