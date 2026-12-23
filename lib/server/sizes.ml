open Burrow
open Query

type t = { documents : int; bytes : int; indexes : (string * int) list }

let nothing = { documents = 0; bytes = 0; indexes = [] }
let of_ e c = let z = Engine.sizes e c in { documents = z.documents; bytes = z.bytes; indexes = z.index_bytes }
let sum = List.fold_left (fun n (_, m) -> n + m) 0

let scale (ask : Ask.t) =
  match Fields.number ask.cmd "scale" with
  | None -> 1
  | Some n when n >= 1 -> n
  | Some n -> Refused.refuse 51024 "BSON field 'scale' value must be >= 1, actual value '%d'" n

(* ---- of a collection ---------------------------------------------------------------------------------- *)

let of_collection ?(scale = 1) t : (string * Bson.t) list =
  let scaled n = Bson.Int (n / scale) in
  [ ("size", scaled t.bytes); ("count", Int t.documents) ]
  @ (if t.documents = 0 then [] else [ ("avgObjSize", Bson.Int (t.bytes / t.documents)) ])
  @ [ ("numOrphanDocs", Int 0); ("storageSize", scaled t.bytes); ("freeStorageSize", Int 0); ("capped", Bool false); ("nindexes", Int (1 + List.length t.indexes));
      ("indexBuilds", Array []); ("totalIndexSize", scaled (sum t.indexes)); ("totalSize", scaled (t.bytes + sum t.indexes));
      ("indexSizes", Document (("_id_", Bson.Int 0) :: List.map (fun (name, n) -> (name, scaled n)) t.indexes)); ("scaleFactor", Int scale) ]

let collection_fields = Fields.[ ("scale", Number) ]

let collection ask =
  let name = Ask.collection ask in
  let t = match Ask.existing ask name with Some (e, c) -> of_ e c | None -> nothing in
  Answer.values (("ns", Bson.str (Ask.namespace ask name)) :: of_collection ~scale:(scale ask) t)

let data_fields = Fields.[ ("keyPattern", Object); ("min", Object); ("max", Object); ("estimate", Flag) ]

(* the whole name stands in it, as in {dataSize: "shop.orders"} *)
let data (ask : Ask.t) =
  let start = Unix.gettimeofday () in
  let whole = Option.value ~default:"" (Fields.text ask.cmd ask.name) in
  let name = match String.index_opt whole '.' with Some i -> String.sub whole (i + 1) (String.length whole - i - 1) | None -> whole in
  let t = match Ask.existing ask (Ask.collection_name ask (Some (String name))) with Some (e, c) -> of_ e c | None -> nothing in
  Answer.values
    [ ("estimate", Bool false); ("size", Int t.bytes); ("numObjects", Int t.documents); ("millis", Int (int_of_float ((Unix.gettimeofday () -. start) *. 1000.))) ]

(* ---- of a database ----------------------------------------------------------------------------------------- *)

let database_fields = Fields.[ ("scale", Number); ("freeStorage", Number) ]

let database (ask : Ask.t) =
  let scale = scale ask in
  let e = Ask.engine_opt ask in
  let all = match e with None -> [] | Some e -> List.map (fun name -> of_ e (Engine.collection e name)) (Engine.collection_names e) in
  let total f = List.fold_left (fun n t -> n + f t) 0 all and scaled n = Bson.Int (n / scale) in
  let bytes = total (fun t -> t.bytes) and documents = total (fun t -> t.documents) and index_bytes = total (fun t -> sum t.indexes) in
  Answer.values
    [ ("db", String ask.db); ("collections", Int (List.length all)); ("views", Int 0); ("objects", Int documents);
      ("avgObjSize", if documents = 0 then Int 0 else Float (float_of_int bytes /. float_of_int documents)); ("dataSize", scaled bytes);
      ("storageSize", scaled bytes); ("indexes", Int (total (fun t -> 1 + List.length t.indexes))); ("indexSize", scaled index_bytes);
      ("totalSize", scaled (bytes + index_bytes)); ("scaleFactor", Int scale) ]
