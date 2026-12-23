open Query

type kind =
  | Any
  | Text
  | Flag
  | Truth
  | Number
  | Count
  | Long
  | Bytes
  | Time
  | Id
  | Uuid
  | Object
  | List
  | Part of t
  | Each of kind
  | Not_null of kind

(* with a bit for each, to see which have come already *)
and t = { kinds : (int * kind) Named.t; needed : string list; others : bool }

let make ?(needed = []) ?(others = false) fields =
  { kinds = Named.of_list (List.mapi (fun i (name, kind) -> (name, ((if i < 62 then 1 lsl i else 0), kind))) fields); needed; others }

let kind t name = Option.map snd (Named.find_opt t.kinds name)

let not_null = List.map (fun (name, kind) -> (name, Not_null kind))

(* ---- checking ----------------------------------------------------------------------------------- *)

let wrong path (v : Bson.t) wanted = Refused.refuse 14 "BSON field '%s' is the wrong type '%s', expected type%s" path (Schema.type_name v) wanted
let missing path name = Refused.refuse 40414 "BSON field '%s.%s' is missing but a required field" path name
let is_number : Bson.t -> bool = function Int _ | Int64 _ | Float _ | Decimal128 _ -> true | _ -> false
let is_negative v = match Bson.as_float v with Some f -> f <= -1. | None -> false

let rec check_in t path fields =
  let one seen (name, v) =
    match Named.find t.kinds name with
    | bit, kind ->
      if seen land bit <> 0 then Refused.refuse 40413 "BSON field '%s.%s' is a duplicate field" path name;
      be kind path name v;
      seen lor bit
    | exception Not_found -> if t.others then seen else Refused.refuse 40415 "BSON field '%s.%s' is an unknown field." path name
  in
  ignore (List.fold_left one 0 fields);
  let there name = match List.assoc_opt name fields with None -> false | Some Bson.Null -> kind t name = Some Any | Some _ -> true in
  List.iter (fun name -> if not (there name) then missing path name) t.needed

and be kind path name (v : Bson.t) =
  let wrong wanted = wrong (path ^ "." ^ name) v wanted in
  match (kind, v) with
  | Not_null Object, Null -> wrong " 'object'"
  | Not_null _, Null -> wrong " 'bool'"
  | Not_null kind, v -> be kind path name v
  | _, Null -> ()
  | Any, _ | Text, String _ | (Flag | Truth), Bool _ | Long, Int64 _ | Bytes, Binary _ | Time, Timestamp _ -> ()
  | Id, Object_id _ | Object, Document _ | List, Array _ -> ()
  | Uuid, Binary { subtype = 4; data } -> if String.length data <> 16 then Refused.refuse 207 "uuid must be a 16-byte binary field with UUID (4) subtype"
  | Uuid, Binary _ -> Refused.refuse 14 "BSON field '%s.%s' is the wrong binData type, expected type 'UUID'" path name
  | Part t, Document fields -> check_in t (path ^ "." ^ name) fields
  | Each kind, Array l ->
    let path = path ^ "." ^ name in
    let one i (v : Bson.t) =
      match (kind, v) with
      | Object, Document _ -> ()
      | Part t, Document fields -> check_in t path fields
      | _ -> be kind path (string_of_int i) v
    in
    List.iteri one l
  | Count, v when is_number v -> if is_negative v then Refused.refuse 2 "BSON field '%s' value must be >= 0, actual value '%s'" name (Bson.to_string v)
  | (Number | Truth), v when is_number v -> ()
  | Text, _ -> wrong " 'string'"
  | Flag, _ -> wrong " 'bool'"
  | Long, _ -> wrong " 'long'"
  | (Bytes | Uuid), _ -> wrong " 'binData'"
  | Time, _ -> wrong " 'timestamp'"
  | Id, _ -> wrong " 'objectId'"
  | (Object | Part _), _ -> wrong " 'object'"
  | (List | Each _), _ -> wrong " 'array'"
  | (Number | Count), _ -> wrong "s '[int, double, long, decimal]'"
  | Truth, _ -> wrong "s '[long, bool, double, int, decimal]'"

let check t name = function
  | Bson.Document ((first, v) :: fields) ->
    (match (kind t first, v) with
     | None, _ | Some Any, _ -> ()
     | Some _, Null -> missing name first
     | Some kind, _ -> be kind name first v);
    check_in t name fields
  | _ -> ()

let check_all t path d = check_in t path (Bson.fields d)

(* ---- reading ------------------------------------------------------------------------------------- *)

let there t name = match Bson.get t name with None | Some Bson.Null -> false | Some _ -> true
let object_ t name : Bson.t = match Bson.get t name with Some (Document _ as d) -> d | _ -> Document []
let object_opt t name = match Bson.get t name with Some (Document _ as d) -> Some d | _ -> None

(* one that is null is as good as not there, in a list too *)
let list t name : Bson.t list = match Bson.get t name with Some (Array l) -> List.filter (fun v -> v <> Bson.Null) l | _ -> []
let text t name = match Bson.get t name with Some (String s) -> Some s | _ -> None

(* cut to a whole one, and to what an integer can hold *)
let whole (v : Bson.t) =
  let of_float f = if Float.is_nan f then 0 else if f >= 0x1p62 then max_int else if f <= -0x1p62 then min_int else int_of_float f in
  match v with
  | Int n -> Some n
  | Int64 n -> Some (if Int64.of_int (Int64.to_int n) = n then Int64.to_int n else if n > 0L then max_int else min_int)
  | v -> Option.map of_float (if is_number v then Bson.as_float v else None)

let exact name (v : Bson.t) =
  match (v, Bson.as_float v) with
  | (Int _ | Int64 _), _ -> whole v
  | _, None -> None
  | _, Some f when Float.is_nan f -> Refused.refuse 9 "Expected an integer, but found NaN in: %s: %s" name (Bson.to_string v)
  | _, Some f when Float.abs f >= 0x1p63 -> Refused.refuse 9 "Cannot represent as a 64-bit integer: %s: %s" name (Bson.to_string v)
  | _, Some f when not (Float.is_integer f) -> Refused.refuse 9 "Expected an integer: %s: %s" name (Bson.to_string v)
  | _ -> whole v

let number t name = Option.bind (Bson.get t name) whole
let long t name = match Bson.get t name with Some (Int64 n) -> Some n | v -> Option.map Int64.of_int (Option.bind v whole)
let flag ?(default = false) t name = match Bson.get t name with None | Some Null -> default | Some v -> Expr.truthy v
