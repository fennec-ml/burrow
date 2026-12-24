open Query

type t = Write.t = { store : Store.t; catalog : Catalog.t; log : Oplog.t; notes : Store.db Lazy.t }
type work = Write.work
type collection = Catalog.collection

let existing t w name = Catalog.existing ~within:w t.catalog name
let described (spec : Key.spec) = Bson.doc (Key.description spec)
let options ?temporary w (c : collection) =
  Create_options.all ?temporary ?collation:c.collation ?storage:c.storage (Catalog.kind w c) ~images:c.images c.validation

let uuid_value uuid = Bson.Binary { subtype = 4; data = uuid }

(* ---- indexes --------------------------------------------------------------------------------------------------- *)

let forget_index t w (c : collection) name =
  match Catalog.index_named c name with
  | None -> false
  | Some index -> Catalog.drop_index t.catalog w c index; true

let drop_index t w c (spec : Key.spec) = if forget_index t w c spec.name then Write.command t w c [ ("dropIndex", described spec) ]
let tell_of_indexes t w c specs = if specs <> [] then Write.command t w c [ ("createIndexes", Array (List.map described specs)) ]

(* ---- dropping --------------------------------------------------------------------------------------------------- *)

let forget t w (c : collection) =
  Catalog.changed_much w c;
  Catalog.drop t.catalog w c

let drop t w c =
  Write.command t w c [ ("drop", Null) ];
  forget t w c

let dropped_all = Bson.Document [ ("dropDatabase", Null) ]

(* It can have been emptied before by other ways, of which this is the end. *)
let ends_with_that t (w : work) =
  let last = Oplog.last t.log w.txn in
  match Oplog.read t.log w.txn ~after:(last.lsn - 1) ~upto:last.lsn 1 with
  | Some ({ what = Command what; _ } :: _, _) -> Bson.same what dropped_all
  | Some ([], _) -> true
  | Some _ | None -> false

(* Of what does not keep its documents by itself nobody hears that it goes with the rest. *)
let drop_all t w =
  let is_plain (c : collection) = match c.kind with Ordinary | Capped _ | Clustered _ -> true | View _ | Series _ -> false in
  let plain, others = List.partition is_plain (Catalog.all t.catalog) in
  let ended = plain = [] && others = [] && ends_with_that t w in
  List.iter (drop t w) plain;
  List.iter (forget t w) others;
  if not ended then Write.command_for_all t w (Bson.fields dropped_all)

(* ---- making one ------------------------------------------------------------------------------------------------- *)

let check_if_view t w ?collation (c : collection) = function Kind.View view -> Views.check t.catalog w ?collation c.name view | _ -> ()

let make t w (c : collection) ~collation ?storage validation ~images kind =
  check_if_view t w ?collation c kind;
  if Option.is_some collation then Catalog.set_collation t.catalog w c collation;
  Catalog.set_validation t.catalog w c validation;
  if images then Catalog.set_images t.catalog w c true;
  if Option.is_some storage then Catalog.set_storage t.catalog w c storage;
  if kind <> Kind.ordinary then Catalog.set_kind t.catalog w c kind;
  let index spec = ignore (Catalog.add_index t.catalog w c spec ~ready:true) in
  match kind with
  | Capped _ when Place.has_ids c -> index (Key.id_in collation)
  | Series { time; meta = Some meta; _ } -> index (Key.spec ~name:(meta ^ "_1_" ^ time ^ "_1") ?collation (Bson.doc [ (meta, Int 1); (time, Int 1) ]))
  | Ordinary | View _ | Capped _ | Clustered _ | Series _ -> ()

let make_another t w c ?uuid ~collation ?storage validation ~images kind =
  Option.iter (Catalog.set_uuid w c) uuid;
  make t w c ~collation ?storage validation ~images kind;
  let uuid = if Write.uuid w c = "" then [ ("uuid", uuid_value c.uuid) ] else [] in
  Write.command t w c (("create", options w c) :: uuid)

(* ---- changing its options ---------------------------------------------------------------------------------------- *)

let fill_index t w c index = Build.fill t (Build.within w) c index

(* what is said of an index, by the names that it is described with *)
let meant = function
  | "unique", on -> [ ("unique", on); ("prepareUnique", Bson.Bool false) ]
  | "forceNonUnique", _ -> [ ("unique", Bson.Bool false) ]
  | change -> [ change ]

(* and what was said of it before *)
let change_index t (w : work) (c : collection) given =
  let name = Option.value ~default:"" (Bson.get_string given "name") in
  match Catalog.index_named c name with
  | None -> Refused.refuse 27 "cannot find index %s for ns %s" name c.name
  | Some i ->
    let given = List.remove_assoc "name" (Bson.fields given) and described = Key.description i.shown in
    let changes = List.concat_map meant given in
    let same = List.filter (fun (option, _) -> not (List.mem_assoc option changes)) described in
    let spec = Key.of_description ~of_series:(Kind.is_series c.kind) (Document (same @ changes)) in
    if spec.unique && not i.shown.unique then begin
      Catalog.settle w;
      if fst (Reader.alike w c i ~bytes:1) <> [] then
        Refused.refuse 359 "Cannot convert the index to unique. Please resolve conflicting documents before running collMod again."
    end;
    Catalog.set_spec t.catalog w c i spec;
    (* a text index has the terms of the documents as entries only while it guards them *)
    if spec.kind = Text && Key.guards spec <> Key.guards i.shown then
      Option.iter (fun i -> fill_index t w c (Catalog.empty_index t.catalog w c i)) (Catalog.index_named c name);
    let was (option, _) =
      match List.assoc_opt option described with
      | None when List.mem option [ "hidden"; "prepareUnique" ] -> Some (option, Bson.Bool false)
      | was -> Option.map (fun v -> (option, v)) was
    in
    Bson.Document (List.filter_map was given)

let change t w (c : collection) options =
  let kind = Kind.changed (Catalog.kind w c) options in
  check_if_view t w ?collation:c.collation c kind;
  let index = Option.map (change_index t w c) (Bson.get options "index") in
  Catalog.set_validation t.catalog w c (Validation.changed c.validation options);
  if Bson.get options Create_options.images <> None then Catalog.set_images t.catalog w c (Create_options.has_images options);
  Catalog.set_kind t.catalog w c kind;
  index

let refuse_while_built w (c : collection) =
  let one (i : Catalog.index) = if not (Catalog.usable w i) then Refused.refuse 12587 "the index %s of %s is being built" i.shown.name c.name in
  List.iter one c.indexes

(* what was is for change streams *)
let modify t w c changes =
  refuse_while_built w c;
  ignore (Write.records t w c);
  let was = options w c in
  let of_index = Option.fold ~none:[] ~some:(fun was -> [ ("indexWas", was) ]) (change t w c changes) in
  Write.command t w c ([ ("modify", changes); ("was", was) ] @ of_index)

let create t w (c : collection) ?uuid ?collation ?storage validation ~images kind =
  let is_alike () = Bson.same (Document (Kind.options (Catalog.kind w c))) (Document (Kind.options kind)) && Collation.same collation c.collation in
  if existing t w c.name = None then make_another t w c ?uuid ~collation ?storage validation ~images kind
  else if not (is_alike ()) then Refused.refuse 48 "%s already exists, but with different options" c.name
  else if not (Bson.same (Validation.all validation) (Validation.all c.validation)) then modify t w c (Validation.all validation)

(* ---- one of another catalog --------------------------------------------------------------------------------------- *)

let make_like t w (other : collection) =
  let c = Catalog.collection t.catalog other.name in
  Catalog.set_uuid w c other.uuid;
  make t w c ~collation:other.collation ?storage:other.storage other.validation ~images:other.images other.kind;
  let add (i : Catalog.index) = if Catalog.index_named c i.spec.name = None then ignore (Catalog.add_index t.catalog w c i.shown ~ready:true) in
  List.iter add other.indexes

(* ---- another name ------------------------------------------------------------------------------------------------ *)

let give_name t w (c : collection) (into : collection) =
  Option.iter (forget t w) (existing t w into.name);
  Catalog.changed_much w c;
  Catalog.changed_much w into;
  Catalog.rename t.catalog w c into

let take_place t w (c : collection) ~of_:(into : collection) more =
  let over = Option.fold ~none:[] ~some:(fun (there : collection) -> [ ("over", uuid_value there.uuid) ]) (existing t w into.name) in
  Write.command t w c ((("rename", Bson.String into.name) :: over) @ more);
  give_name t w c into

let rename t w name ~replace (into : collection) =
  match existing t w name with
  | None -> Refused.refuse 26 "Source collection %s does not exist" name
  | Some c ->
    refuse_while_built w c;
    Views.refuse w c;
    if (not replace) && existing t w into.name <> None then Refused.refuse 48 "target namespace exists";
    take_place t w c ~of_:into []

(* ---- made anew --------------------------------------------------------------------------------------------------- *)

(* MongoDB makes a collection with a name of its own, which then takes the place of the other, and that is what change streams
   tell. Here nobody can see it before. *)
let begin_anew t w name (like : collection) kind =
  let c = Catalog.passing t.catalog name in
  make t w c ~collation:like.collation ?storage:like.storage like.validation ~images:like.images kind;
  Write.command t w c [ ("create", options ~temporary:true w c) ];
  c

(* Nobody is told of the documents: whoever follows the log takes them out of his own. *)
let take_documents t w ~from (c : collection) =
  Capped.take t.catalog w c ~from;
  List.iter (fill_index t w c) c.indexes

let cap t w (c : collection) ~size =
  refuse_while_built w c;
  Views.refuse w c;
  ignore (Write.records t w c);
  let capped = begin_anew t w (Printf.sprintf "tmp%s.convertToCapped.%s" (Id.random_id ~n:5 ()) c.name) c (Kind.capped size) in
  take_documents t w ~from:c capped;
  take_place t w capped ~of_:c [ ("filled", Bson.int size) ]

(* If it is to be a time series, it is one already with the same options, or it is not there. *)
let wanted_kind t w (into : collection) series =
  match (series, Catalog.kind w into) with
  | None, Capped _ -> Refused.refuse 17152 "namespace '%s' is capped so it can't be used for $out" into.name
  | None, kind -> Views.refuse w into; kind
  | Some options, _ when existing t w into.name = None -> Kind.series_of options
  | Some options, (Series there as kind) ->
    let has = Kind.measured there in
    if (match Kind.series_of options with Series wanted -> Bson.same (Kind.measured wanted) has | _ -> false) then kind
    else
      Refused.refuse 7406103 "Time-series options inputted must match the existing time-series collection. Received: %s Found: %s" (Bson.to_string options)
        (Bson.to_string has)
  | Some _, _ -> Refused.refuse 7268700 "Cannot create a time-series collection from a non time-series collection or view."

let fill t w ?series (into : collection) : Output.writing =
  let kind = wanted_kind t w into series in
  let c = begin_anew t w ("tmp.agg_out." ^ Id.random_id ()) into kind in
  let specs = List.filter_map (fun (i : Catalog.index) -> if Catalog.usable w i then Some i.shown else None) into.indexes in
  let specs = List.filter (fun spec -> not (Key.known spec (List.map (fun (i : Catalog.index) -> i.shown) c.indexes))) specs in
  List.iter (fun spec -> tell_of_indexes t w c [ spec ]) specs;
  let insert, check =
    match kind with
    | Series series -> ((fun doc -> Packing.insert t w c series doc), Packing.refuse_arrays w c series)
    | Ordinary | View _ | Capped _ | Clustered _ -> ((fun doc -> Write.insert t w c doc), ignore)
  in
  let finish () =
    Catalog.settle w;
    List.iter (fun spec -> check spec; fill_index t w c (Catalog.add_index t.catalog w c spec ~ready:true)) specs;
    take_place t w c ~of_:into []
  in
  { push = (fun doc -> Catalog.keep_pace w; ignore (insert doc); true); finish }

(* ---- as the log says --------------------------------------------------------------------------------------------- *)

let replay t w (e : Oplog.entry) what =
  let collection name = Catalog.collection t.catalog name and there = existing t w e.ns in
  match Bson.fields what with
  | [ ("dropIndex", spec) ] -> Option.iter (fun c -> ignore (forget_index t w c (Option.get (Bson.get_string spec "name")))) there
  | [ ("drop", _) ] -> Option.iter (forget t w) there
  | [ ("dropDatabase", _) ] -> List.iter (forget t w) (Catalog.all t.catalog)
  | ("rename", String into) :: more ->
    let give_name c =
      if List.mem_assoc "filled" more then Option.iter (fun from -> take_documents t w ~from c) (existing t w into);
      give_name t w c (collection into)
    in
    Option.iter give_name there
  | ("create", options) :: _ ->
    let c = collection e.ns in
    Catalog.set_uuid w c (match Bson.get what "uuid" with Some (Binary { data; _ }) -> data | _ -> e.uuid);
    make t w c ~collation:(Create_options.collation options) ?storage:(Create_options.storage options) (Validation.of_options options)
      ~images:(Create_options.has_images options) (Kind.of_options options)
  | ("modify", options) :: _ -> ignore (change t w (collection e.ns) options)
  | _ -> ()
