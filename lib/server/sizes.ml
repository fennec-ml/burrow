open Burrow
open Query

type t = { kind : Kind.t; sizes : Engine.sizes; unfinished : string list }

let of_ ask name =
  match Ask.existing ask name with
  | Some (e, c) ->
    Ask.no_view ask c;
    Some { kind = Engine.kind c; sizes = Engine.sizes e ?tx:(Ask.tx ask) ~pace:(Ask.pace ask) c; unfinished = Indexes.unfinished c }
  | None -> Option.map (fun (kind, sizes) -> { kind; sizes; unfinished = [] }) (Derived.sizes ask name)

let sum of_ = List.fold_left (fun n v -> n + of_ v) 0
let in_indexes t = sum snd t.sizes.index_bytes

(* the documents lie by their _id, which takes no room of its own *)
let indexes t = (match t.kind with Ordinary -> [ ("_id_", 0) ] | Capped _ | Clustered _ | Series _ | View _ -> []) @ t.sizes.index_bytes

(* ---- of a collection ---------------------------------------------------------------------------------- *)

let scale options =
  match Fields.number options "scale" with
  | None -> 1
  | Some n when n >= 1 -> min n 0x7fffffff
  | Some n -> Refused.refuse 2 "BSON field 'scale' value must be >= 1, actual value '%d'" n

let limits kind ~scale : (string * Bson.t) list =
  match (kind : Kind.t) with
  | Capped { size; most } -> [ ("capped", Bool true); ("max", Int (Option.value ~default:0 most)); ("maxSize", Int (size / scale)) ]
  | _ -> [ ("capped", Bool false) ]

(* How many there are. In a time series these are its buckets, and nobody should take them for the measurements. *)
let counted { kind; sizes = { Engine.documents; weight; _ }; _ } : (string * Bson.t) list =
  let as_ number average = (number, Bson.Int documents) :: (if documents = 0 then [] else [ (average, Bson.Int (weight / documents)) ]) in
  match kind with Series _ -> [ ("timeseries", Document (as_ "bucketCount" "avgBucketSize")) ] | _ -> as_ "count" "avgObjSize"

let of_collection ~scale t : (string * Bson.t) list =
  let scaled n = Bson.Int (n / scale) and { Engine.weight; bytes; _ } = t.sizes and indexes = indexes t in
  (* only here the documents of a clustered collection count as one *)
  let number = List.length indexes + match t.kind with Clustered _ -> 1 | _ -> 0 in
  (("size", scaled weight) :: counted t)
  @ [ ("numOrphanDocs", Bson.Int 0); ("storageSize", scaled bytes); ("freeStorageSize", Int 0) ]
  @ limits t.kind ~scale
  @ [ ("nindexes", Bson.Int number); ("indexBuilds", Array (List.map Bson.str t.unfinished)); ("totalIndexSize", scaled (in_indexes t)); ("totalSize", scaled (bytes + in_indexes t));
      ("indexSizes", Document (List.map (fun (name, n) -> (name, scaled n)) indexes)); ("scaleFactor", Int scale) ]

let of_none ~scale : (string * Bson.t) list =
  List.map (fun name -> (name, Bson.Int 0)) [ "size"; "count"; "numOrphanDocs"; "storageSize"; "totalSize"; "nindexes"; "totalIndexSize" ]
  @ [ ("indexSizes", Document []); ("scaleFactor", Int scale) ]

let collection_fields = Fields.[ ("scale", Number); ("verbose", Flag) ]

let collection (ask : Ask.t) =
  let name = Ask.collection ask and scale = scale ask.cmd in
  Answer.values (("ns", Bson.str (Ask.namespace ask name)) :: Option.fold ~none:(of_none ~scale) ~some:(of_collection ~scale) (of_ ask name))

(* ---- of a database ----------------------------------------------------------------------------------------- *)

let database_fields = Fields.[ ("scale", Number); ("freeStorage", Number) ]

let of_disk { Store.disk_bytes; disk_free_bytes; _ } = (Int64.to_int disk_bytes, Int64.to_int (Int64.sub disk_bytes disk_free_bytes))

let database (ask : Ask.t) =
  let scale = Option.value ~default:1 (Fields.number ask.cmd "scale") in
  if scale < 1 || scale > 1 lsl 50 then Refused.refuse 2 "Scale factor must be greater than zero and less than or equal to 2^50";
  let e = Ask.engine_opt ask in
  let names = Option.fold ~none:[] ~some:(fun e -> List.map (Engine.collection e) (Engine.collection_names e)) e in
  let views, stored = List.partition Engine.is_view names in
  let all = List.filter_map (of_ ask) (List.map Engine.name stored @ Derived.names ask) and usage = Option.map Engine.usage e in
  let total of_ = sum of_ all and count n = Bson.Int64 (Int64.of_int n) and scaled n = Bson.Float (float_of_int n /. float_of_int scale) in
  let weight = total (fun t -> t.sizes.weight) and bytes = total (fun t -> t.sizes.bytes) and documents = total (fun t -> t.sizes.documents) in
  (* it is free for all alike *)
  let free name = if Fields.flag ask.cmd "freeStorage" then [ (name, scaled (Option.fold ~none:0 ~some:(fun u -> Int64.to_int u.Store.free_bytes) usage)) ] else [] in
  let disk, used = Option.fold ~none:(0, 0) ~some:of_disk usage in
  Answer.values
    ([ ("db", Bson.String ask.db); ("collections", count (List.length all)); ("views", count (List.length views)); ("objects", count documents);
       ("avgObjSize", Float (if documents = 0 then 0. else float_of_int weight /. float_of_int documents)); ("dataSize", scaled weight); ("storageSize", scaled bytes) ]
    @ free "freeStorageSize"
    @ [ ("indexes", count (total (fun t -> List.length (indexes t)))); ("indexSize", scaled (total in_indexes)); ("totalSize", scaled (bytes + total in_indexes)) ]
    @ free "totalFreeStorageSize"
    @ [ ("scaleFactor", count scale); ("fsUsedSize", scaled used); ("fsTotalSize", scaled disk) ])
