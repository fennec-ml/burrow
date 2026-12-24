open Query

type t = { w : Bson.t option; wtimeout : int; durable : bool }

let fields = Fields.(make [ ("w", Any); ("j", Truth); ("fsync", Truth); ("wtimeout", Any); ("provenance", Text) ])

let check_w ~alone (w : Bson.t) =
  match (w, Bson.as_float w) with
  | _, Some n when Float.is_nan n -> Refused.refuse 9 "w cannot be NaN"
  | Document [], _ -> Refused.refuse 9 "tagged write concern requires tags"
  | String s, _ when String.contains s '\000' -> Refused.refuse 9 "w has illegal embedded NUL byte, w: %s" s
  | _, Some n when n <= -1. || n >= 51. -> Refused.refuse 9 "w has to be a non-negative number and not greater than 50; found: %s" (Message.value w)
  | _, Some n when n > 1. && alone -> Refused.refuse 2 "cannot use 'w' > 1 when a host is not replicated"
  | _, Some _ | String "majority", _ -> ()
  | Document tags, _ when List.exists (fun (_, v) -> not (Fields.is_number v)) tags ->
    let name, v = List.find (fun (_, v) -> not (Fields.is_number v)) tags in
    Refused.refuse 9 "tags must be a single level document with only number values; found: %s: %s" name (Message.value v)
  | (String _ | Document _), _ when not alone -> ()
  | (String _ | Document _), _ -> Refused.refuse 2 "cannot use non-majority 'w' mode %s when a host is not a member of a replica set" (Message.value w)
  | _ -> Refused.refuse 9 "w has to be a number, string, or object; found: %s" (Schema.type_name w)

let read ~alone d =
  Fields.check_all fields "WriteConcernOptions" d;
  let j = Fields.flag d "j" and w = match Bson.get d "w" with Some Null -> None | w -> w in
  if j && Fields.flag d "fsync" then Refused.refuse 9 "fsync and j options cannot be used together";
  Option.iter (check_w ~alone) w;
  let wtimeout = Option.value ~default:0 (Option.bind (Bson.get d "wtimeout") Fields.whole) in
  if wtimeout > 0x7fffffff then Refused.refuse 9 "wtimeout must be a 32-bit integer";
  { w; wtimeout; durable = j || Fields.flag d "fsync" || w = Some (String "majority") }

let unsatisfied t =
  match t.w with
  | Some (String "majority") | None -> None
  | Some (String mode) -> Some (79, Printf.sprintf "No write concern mode named '%s' found in replica set configuration" mode)
  | Some (Document ((tag, _) :: _)) -> Some (4, Printf.sprintf "No replica set tag key %s in config" tag)
  | Some w -> if Option.value ~default:0. (Bson.as_float w) > 1. then Some (100, "Not enough data-bearing nodes") else None
