open Burrow
open Query

(* ---- collMod --------------------------------------------------------------------------------------------- *)

let span_fields = Fields.(make [ ("granularity", Text); ("bucketMaxSpanSeconds", Number); ("bucketRoundingSeconds", Number) ])

let fields =
  Creating.validation_fields
  @ Fields.[ ("index", Part Indexes.change_fields); ("viewOn", Text); ("pipeline", Each Object); ("expireAfterSeconds", Any); ("cappedSize", Number);
             ("cappedMax", Number); ("timeseries", Part span_fields); ("changeStreamPreAndPostImages", Part Creating.images_fields); ("dryRun", Flag) ]

let of_an_index = [ "index"; "dryRun" ]

let check_rule c options =
  match Validation.changed (Engine.validation c) options with
  | _ -> ()
  | exception Refused.Refused (code, why) -> Refused.refuse code "Parsing of collection validator failed :: caused by :: %s" why

(* It says whether an index can be made unique. *)
let check_dry_run = function
  | None -> Refused.refuse 72 "dry run mode requires an valid index modification."
  | Some index when Fields.flag index "unique" -> ()
  | Some _ -> Refused.refuse 72 "dry run mode requires an index modification with unique: true."

let change (ask : Ask.t) =
  let cmd = ask.cmd and name = Ask.collection ask in
  Heed.while_used ask [ name ];
  let e, c = match Ask.existing ask name with Some there -> there | None -> Refused.refuse 26 "ns does not exist" in
  let given = List.filter (fun (name, _) -> List.mem_assoc name fields && Fields.there cmd name) (Bson.fields cmd) in
  (match Kind.changed (Engine.kind c) (Document given) with
   | View view when given <> [] -> Creating.check_view ask ?collation:(Engine.collation c) name view
   | _ -> ());
  Creating.check_images ask;
  Creating.check_levels ask;
  let index = Fields.object_opt cmd "index" in
  if name = Kind.profile && Fields.there cmd "validator" then
    Refused.refuse 72 "Document validators not allowed on system collection %s with UUID %s" (Ask.namespace ask name) (Message.uuid (Engine.uuid c));
  let of_index, answer = Option.fold ~none:([], []) ~some:(Indexes.change ask c) index in
  let of_the_collection = List.filter (fun (name, _) -> not (List.mem name of_an_index)) given in
  check_rule c (Bson.Document of_the_collection);
  if Fields.flag cmd "dryRun" then begin
    check_dry_run index;
    Indexes.check_unlike e c of_index;
    []
  end
  else begin
    (try Engine.modify e c (Document (of_index @ of_the_collection))
     with Refused.Refused (359, _) as alike -> Indexes.check_unlike e c of_index; raise alike);
    Answer.values answer
  end

(* ---- into capped ones -------------------------------------------------------------------------------------- *)

let source (ask : Ask.t) name =
  match Ask.existing ask name with
  | Some (e, c) -> Ask.no_view ask c; (e, c)
  | None -> Refused.refuse 26 "source collection %s does not exist" (Ask.namespace ask name)

let size cmd =
  match Fields.number cmd "size" with Some n when n > 0 -> n | _ -> Refused.refuse 72 "Capped collection size must be greater than zero"

let cap_fields = Fields.[ ("size", Any); ("max", Any) ]

let cap ask =
  let name = Ask.to_write ask (Ask.collection ask) in
  Heed.while_used ask [ name ];
  let e, c = source ask name in
  Engine.cap e c ~size:(size ask.cmd);
  []

let copy_fields = Fields.[ ("toCollection", Any); ("size", Any) ]

(* The oldest documents leave while the others come, as in every capped one. *)
let copy ask =
  let name = Ask.collection ask in
  let into =
    match Bson.get ask.cmd "toCollection" with
    | Some (String _ as into) -> Ask.to_write ask (Ask.collection_name ask (Some into))
    | _ -> Refused.refuse 14 "'toCollection' must be of type String"
  in
  let e, c = source ask name in
  if Ask.existing ask into <> None then
    Refused.refuse 48 "cloneCollectionAsCapped failed - destination collection %s already exists. source collection: %s" (Ask.namespace ask into)
      (Ask.namespace ask name);
  let most = match Engine.kind c with Capped { most; _ } -> most | _ -> None in
  let kind = Kind.capped ?most (size ask.cmd) in
  let fill tx =
    let copy = Creating.copy e ~tx c ~kind into in
    List.iter (fun doc -> ignore (Engine.insert e ~tx copy doc)) (Engine.find e ~tx c ~sort:(Bson.doc [ ("$natural", Int 1) ]) (Document []))
  in
  Writing.as_one ask (Writing.into ask into) (fun tx -> Engine.unchecked tx (fun tx -> Engine.verbatim tx fill));
  []
