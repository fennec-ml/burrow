open Query

let options w (c : Catalog.collection) = Create_options.all (Catalog.kind w c) ~images:c.images c.validation
let check (t : Write.t) w (c : Catalog.collection) = function Kind.View view -> Views.check t.catalog w c.name view | _ -> ()

let quietly (t : Write.t) (w : Write.work) (c : Catalog.collection) validation ~images kind =
  check t w c kind;
  Catalog.set_validation t.catalog w c validation;
  if images then Catalog.set_images t.catalog w c true;
  if kind <> Kind.ordinary then Catalog.set_kind t.catalog w c kind;
  let index spec = ignore (Catalog.add_index t.catalog w c spec ~ready:true) in
  match kind with
  | Capped _ when Place.has_ids c -> index Key.id
  | Series { time; meta = Some meta; _ } -> index (Key.spec ~name:(meta ^ "_1_" ^ time ^ "_1") (Bson.doc [ (meta, Int 1); (time, Int 1) ]))
  | Ordinary | View _ | Capped _ | Clustered _ | Series _ -> ()

let uuid_value uuid = Bson.Binary { subtype = 4; data = uuid }

let collection t w (c : Catalog.collection) ?validation ?(images = false) kind =
  quietly t w c validation ~images kind;
  Write.command t w c (("create", options w c) :: if Write.uuid w c = "" then [ ("uuid", uuid_value c.uuid) ] else [])

let series (t : Write.t) w (c : Catalog.collection) how =
  match (Catalog.existing ~within:w t.catalog c.name, Catalog.series w c, Kind.series_of how) with
  | None, _, kind -> collection t w c kind
  | Some _, Some there, Series wanted when Bson.same (Kind.measured there) (Kind.measured wanted) -> ()
  | Some _, Some there, _ ->
    Refused.refuse 7406103 "Time-series options inputted must match the existing time-series collection. Received: %s Found: %s" (Bson.to_string how)
      (Bson.to_string (Kind.measured there))
  | Some _, None, _ -> Refused.refuse 7268700 "Cannot create a time-series collection from a non time-series collection or view."
