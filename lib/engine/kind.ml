open Query

type view = { on : string; pipeline : Bson.t list }
type capped = { size : int; most : int option }
type clustered = { name : string; expire_after : int option }
type span = Seconds | Minutes | Hours | Every of int
type series = { time : string; meta : string option; span : span; expire_after : int option }
type t = Ordinary | View of view | Capped of capped | Clustered of clustered | Series of series

let ordinary = Ordinary

(* ---- making one --------------------------------------------------------------------------------- *)

let view ~on pipeline =
  if on = "" then Refused.refuse 2 "'viewOn' cannot be empty";
  View { on; pipeline }

let largest = 1 lsl 50
let no_limit = 0x7FFFFFFF

let capped ?most size =
  if size < 1 then Refused.refuse 2 "BSON field 'size' value must be >= 1, actual value '%d'" size;
  if size > largest then Refused.refuse 2 "BSON field 'size' value must be <= %d, actual value '%d'" largest size;
  let limit n = if n > no_limit then Refused.refuse 2 "BSON field 'max' value must be < %d, actual value '%d'" (no_limit + 1) n else if n <= 0 then no_limit else n in
  Capped { size; most = Option.map limit most }

let not_negative = function
  | Some seconds when seconds < 0 -> Refused.refuse 72 "TTL index 'expireAfterSeconds' option cannot be less than 0"
  | _ -> ()

let clustered ?(name = "_id_") ?expire_after () =
  not_negative expire_after;
  Clustered { name; expire_after }

let seconds = function Seconds -> 3600 | Minutes -> 86_400 | Hours -> 2_592_000 | Every n -> n
let longest = 31_536_000

let series ?meta ?(span = Seconds) ?expire_after time =
  not_negative expire_after;
  let top what name =
    if String.contains name '.' then Refused.refuse 72 "'%s' must be a top-level field and not contain a '.'" what;
    if name = "" || name.[0] = '$' then Refused.refuse 2 "The 'timeField' or 'metaField' cannot start with '$'"
  in
  top "timeField" time;
  Option.iter (top "metaField") meta;
  if meta = Some "_id" then Refused.refuse 72 "'metaField' cannot be \"_id\"";
  if meta = Some time then Refused.refuse 72 "'metaField' and 'timeField' cannot be the same field";
  if seconds span < 1 || seconds span > longest then Refused.refuse 2 "BSON field 'bucketMaxSpanSeconds' value must be >= 1 and <= %d, actual value '%d'" longest (seconds span);
  Series { time; meta; span; expire_after }

(* ---- as MongoDB writes them ------------------------------------------------------------------------ *)

let long n : Bson.t = Int64 (Int64.of_int n)
let number n : Bson.t = if Bson.is_int32 n then Int n else long n
let given name v = Option.fold ~none:[] ~some:(fun v -> [ (name, v) ]) v
let expiry = given "expireAfterSeconds"
let names = [ (Seconds, "seconds"); (Minutes, "minutes"); (Hours, "hours") ]

let options = function
  | Ordinary -> []
  | View { on; pipeline } -> [ ("viewOn", Bson.String on); ("pipeline", Array pipeline) ]
  | Capped { size; most } -> [ ("capped", Bson.Bool true); ("size", number size) ] @ given "max" (Option.map number most)
  | Clustered { name; expire_after } ->
    let index = [ ("v", Bson.Int 2); ("key", Bson.doc [ ("_id", Int 1) ]); ("name", String name); ("unique", Bool true) ] in
    ("clusteredIndex", Bson.Document index) :: expiry (Option.map long expire_after)
  | Series { time; meta; span; expire_after } ->
    let how =
      match span with
      | Every n -> [ ("bucketRoundingSeconds", number n); ("bucketMaxSpanSeconds", number n) ]
      | span -> [ ("granularity", Bson.String (List.assoc span names)); ("bucketMaxSpanSeconds", number (seconds span)) ]
    in
    let fields = ("timeField", Bson.String time) :: given "metaField" (Option.map Bson.str meta) in
    expiry (Option.map long expire_after) @ [ ("timeseries", Bson.Document (fields @ how)) ]

let of_options d =
  let whole d name = Option.map int_of_float (Option.bind (Bson.get d name) Bson.as_float) in
  let expire_after = whole d "expireAfterSeconds" in
  match (Bson.get d "viewOn", Bson.get d "capped", Bson.get d "clusteredIndex", Bson.get d "timeseries") with
  | Some (String on), _, _, _ -> View { on; pipeline = Option.value ~default:[] (Bson.get_list d "pipeline") }
  | _, Some capped, _, _ when Expr.truthy capped -> Capped { size = Option.value ~default:largest (whole d "size"); most = whole d "max" }
  | _, _, Some index, _ -> Clustered { name = Option.value ~default:"_id_" (Bson.get_string index "name"); expire_after }
  | _, _, _, Some how ->
    let span =
      match List.find_opt (fun (_, name) -> Bson.get_string how "granularity" = Some name) names with
      | Some (span, _) -> span
      | None -> Option.fold ~none:Seconds ~some:(fun n -> Every n) (whole how "bucketMaxSpanSeconds")
    in
    Series { time = Option.value ~default:"" (Bson.get_string how "timeField"); meta = Bson.get_string how "metaField"; span; expire_after }
  | _ -> Ordinary
