open Burrow
open Query

type t = { kind : Kind.t; sizes : Engine.sizes }

let of_ ask name =
  match Ask.existing ask name with
  | Some (e, c) -> Some { kind = Engine.kind c; sizes = Engine.sizes e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) c }
  | None -> Option.map (fun (kind, sizes) -> { kind; sizes }) (Derived.sizes ask name)

let nothing : Engine.sizes = { documents = 0; weight = 0; exact = true; bytes = 0; index_bytes = [] }
let sizes_of = Option.fold ~none:nothing ~some:(fun t -> t.sizes)
let of_indexes (t : Engine.sizes) = List.fold_left (fun n (_, m) -> n + m) 0 t.index_bytes

let scale options =
  match Fields.number options "scale" with
  | None -> 1
  | Some n when n >= 1 -> n
  | Some n -> Refused.refuse 2 "BSON field 'scale' value must be >= 1, actual value '%d'" n

(* ---- of a collection ---------------------------------------------------------------------------------- *)

let of_collection ?(scale = 1) found : (string * Bson.t) list =
  let scaled n = Bson.Int (n / scale) and t = sizes_of found in
  let on_id = if found = None then [] else [ ("_id_", Bson.Int 0) ] in
  let limits =
    match found with
    | Some { kind = Capped { size; most }; _ } ->
      (("capped", Bson.Bool true) :: Option.fold ~none:[] ~some:(fun n -> [ ("max", Bson.Int n) ]) most) @ [ ("maxSize", scaled size) ]
    | _ -> [ ("capped", Bool false) ]
  in
  let indexes = on_id @ List.map (fun (name, n) -> (name, scaled n)) t.index_bytes in
  [ ("size", scaled t.weight); ("count", Bson.Int t.documents) ]
  @ (if t.documents = 0 then [] else [ ("avgObjSize", Bson.Int (t.weight / t.documents)) ])
  @ [ ("numOrphanDocs", Bson.Int 0); ("storageSize", scaled t.bytes); ("freeStorageSize", Int 0) ]
  @ limits
  @ [ ("nindexes", Bson.Int (List.length indexes)); ("indexBuilds", Array []); ("totalIndexSize", scaled (of_indexes t)); ("totalSize", scaled (t.bytes + of_indexes t));
      ("indexSizes", Document indexes); ("scaleFactor", Int scale) ]

let collection_fields = Fields.[ ("scale", Number) ]

let collection (ask : Ask.t) =
  let name = Ask.collection ask in
  Answer.values (("ns", Bson.str (Ask.namespace ask name)) :: of_collection ~scale:(scale ask.cmd) (of_ ask name))

let data_fields = Fields.[ ("dataSize", Text); ("keyPattern", Object); ("min", Object); ("max", Object); ("estimate", Truth) ]

(* the whole name stands in it, as in {dataSize: "shop.orders"} *)
let data (ask : Ask.t) =
  let start = Unix.gettimeofday () in
  let whole = Option.value ~default:"" (Fields.text ask.cmd ask.name) in
  let name = match String.index_opt whole '.' with Some i -> String.sub whole (i + 1) (String.length whole - i - 1) | None -> whole in
  List.iter (fun option -> if Fields.there ask.cmd option then Ask.refuse_option option) [ "keyPattern"; "min"; "max" ];
  let t = sizes_of (of_ ask (Ask.collection_name ask (Some (String name)))) in
  let long n = Bson.Int64 (Int64.of_int n) and estimate = Fields.flag ask.cmd "estimate" || not t.exact in
  Answer.values
    [ ("size", long t.weight); ("numObjects", long t.documents); ("millis", long (int_of_float ((Unix.gettimeofday () -. start) *. 1000.))); ("estimate", Bool estimate) ]

(* ---- of a database ----------------------------------------------------------------------------------------- *)

let database_fields = Fields.[ ("scale", Number); ("freeStorage", Number) ]

let database (ask : Ask.t) =
  let scale = scale ask.cmd in
  if scale > 1 lsl 50 then Refused.refuse 2 "Scale factor must be greater than zero and less than or equal to 2^50";
  let names = Option.fold ~none:[] ~some:Engine.collection_names (Ask.engine_opt ask) in
  let all = List.filter_map (fun name -> Option.map (fun t -> t.sizes) (of_ ask name)) names in
  let total f = List.fold_left (fun n t -> n + f t) 0 all in
  let weight = total (fun t -> t.weight) and bytes = total (fun t -> t.bytes) and documents = total (fun t -> t.documents) and of_indexes = total of_indexes in
  let count n = Bson.Int64 (Int64.of_int n) and scaled n = Bson.Float (float_of_int n /. float_of_int scale) in
  Answer.values
    [ ("db", String ask.db); ("collections", count (List.length all)); ("views", count 0); ("objects", count documents);
      ("avgObjSize", Float (if documents = 0 then 0. else float_of_int weight /. float_of_int documents)); ("dataSize", scaled weight);
      ("storageSize", scaled bytes); ("indexes", count (total (fun t -> 1 + List.length t.index_bytes))); ("indexSize", scaled of_indexes);
      ("totalSize", scaled (bytes + of_indexes)); ("scaleFactor", count scale) ]
