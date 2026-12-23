open Query

type t = { w : Bson.t option; wtimeout : int; durable : bool }

let fields = Fields.(make [ ("w", Any); ("j", Truth); ("fsync", Truth); ("wtimeout", Any); ("provenance", Text) ])

let check_w ~alone (w : Bson.t) =
  match (w, Bson.as_float w) with
  | _, Some n when n < 0. || n > 50. -> Refused.refuse 9 "w has to be a non-negative number and not greater than 50; found: %s" (Shown.value w)
  | _, Some n when n > 1. && alone -> Refused.refuse 2 "cannot use 'w' > 1 when a host is not replicated"
  | _, Some _ | String "majority", _ -> ()
  | (String _ | Document _), _ when not alone -> ()
  | (String _ | Document _), _ -> Refused.refuse 2 "cannot use non-majority 'w' mode %s when a host is not a member of a replica set" (Shown.value w)
  | _ -> Refused.refuse 9 "w has to be a number, string, or object; found: %s" (Schema.type_name w)

let read ~alone d =
  Fields.check_all fields "WriteConcernOptions" d;
  let j = Fields.flag d "j" and w = Bson.get d "w" in
  if j && Fields.flag d "fsync" then Refused.refuse 9 "fsync and j options cannot be used together";
  Option.iter (check_w ~alone) w;
  { w; wtimeout = Option.value ~default:0 (Option.bind (Bson.get d "wtimeout") Fields.whole); durable = j || Fields.flag d "fsync" || w = Some (String "majority") }

let unsatisfied t =
  match t.w with
  | Some (String "majority") | None -> None
  | Some (String mode) -> Some (79, Printf.sprintf "No write concern mode named '%s' found in replica set configuration" mode)
  | Some (Document ((tag, _) :: _)) -> Some (4, Printf.sprintf "No replica set tag key %s in config" tag)
  | Some w -> if Option.value ~default:0. (Bson.as_float w) > 1. then Some (100, "Not enough data-bearing nodes") else None
