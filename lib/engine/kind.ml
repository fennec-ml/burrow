open Query

type view = { on : string; pipeline : Bson.t list }
type capped = { size : int; most : int option }
type clustered = { name : string; expire_after : int option }
type span = Seconds | Minutes | Hours | Every of int
type series = { time : string; meta : string option; span : span; expire_after : int option }
type t = Ordinary | View of view | Capped of capped | Clustered of clustered | Series of series

let profile = "system.profile"

let ordinary = Ordinary

(* ---- making one --------------------------------------------------------------------------------- *)

let view ~on pipeline =
  if on = "" then Refused.refuse 2 "'viewOn' cannot be empty";
  View { on; pipeline }

let largest = 1 lsl 50
let no_limit = 0x7FFFFFFF

(* the two are called otherwise by [collMod] *)
let capped_by (size_field, most_field) ?most size =
  if size < 1 then Refused.refuse 2 "BSON field '%s' value must be >= 1, actual value '%d'" size_field size;
  if size > largest then Refused.refuse 2 "BSON field '%s' value must be <= %d, actual value '%d'" size_field largest size;
  let limit n =
    if n > no_limit then Refused.refuse 2 "BSON field '%s' value must be < %d, actual value '%d'" most_field (no_limit + 1) n else if n <= 0 then no_limit else n
  in
  Capped { size; most = Option.map limit most }

let capped = capped_by ("size", "max")

(* nothing is older than the clock, which begins with 1970 *)
let check_expiry = function
  | Some seconds when seconds < 0 -> Refused.refuse 72 "TTL index 'expireAfterSeconds' option cannot be less than 0"
  | Some seconds when float_of_int seconds > Unix.time () ->
    Refused.refuse 72 "TTL index 'expireAfterSeconds' option cannot exceed time since last epoch (%.0fs) found %d" (Unix.time ()) seconds
  | _ -> ()

let clustered ?(name = "_id_") ?expire_after () =
  check_expiry expire_after;
  Clustered { name; expire_after }

let seconds = function Seconds -> 3600 | Minutes -> 86_400 | Hours -> 2_592_000 | Every n -> n
let rounding = function Seconds -> 60 | Minutes -> 3600 | Hours -> 86_400 | Every n -> n
let names = [ (Seconds, "seconds"); (Minutes, "minutes"); (Hours, "hours") ]
let longest = 31_536_000

let every_of ~rounding n =
  if n < 1 then Refused.refuse 2 "BSON field 'bucketMaxSpanSeconds' value must be >= 1, actual value '%d'" n;
  if n > longest then Refused.refuse 2 "BSON field 'bucketMaxSpanSeconds' value must be <= %d, actual value '%d'" longest n;
  if rounding <> Some n then Refused.refuse 72 "Time-series 'bucketRoundingSeconds' must be equal to 'bucketMaxSpanSeconds'";
  Every n

let span ?granularity ?every:n ?rounding () =
  match (granularity, n) with
  | None, None when rounding <> None -> Refused.refuse 72 "Time-series 'bucketRoundingSeconds' must be equal to 'bucketMaxSpanSeconds'"
  | None, None -> Seconds
  | None, Some n -> every_of ~rounding n
  | Some name, _ -> (
    match (List.find_opt (fun (_, known) -> known = name) names, n) with
    | None, _ -> Refused.refuse 2 "Enumeration value '%s' for field 'create.timeseries.granularity' is not a valid value." name
    | Some (span, _), Some n when n <> seconds span ->
      Refused.refuse 72 "Time-series 'bucketMaxSpanSeconds' cannot be set to a value other than the default of %d for the provided granularity" (seconds span)
    | Some (span, _), _ -> span)

let series ?meta ?(span = Seconds) ?expire_after time =
  check_expiry expire_after;
  let top what name =
    if String.contains name '.' then Refused.refuse 72 "'%s' must be a top-level field and not contain a '.'" what;
    if String.starts_with ~prefix:"$" name then Refused.refuse 2 "The 'timeField' or 'metaField' cannot start with '$'"
  in
  top "timeField" time;
  Option.iter (top "metaField") meta;
  if meta = Some "_id" then Refused.refuse 72 "'metaField' cannot be \"_id\"";
  if meta = Some time then Refused.refuse 72 "'metaField' cannot be the same as 'timeField'";
  Series { time; meta; span; expire_after }

let is_series = function Series _ -> true | Ordinary | View _ | Capped _ | Clustered _ -> false

(* ---- as MongoDB writes them ------------------------------------------------------------------------ *)

let long n : Bson.t = Int64 (Int64.of_int n)
let number n : Bson.t = if Bson.is_int32 n then Int n else long n
let given name v = Option.fold ~none:[] ~some:(fun v -> [ (name, v) ]) v
let expiry = given "expireAfterSeconds"

let measured { time; meta; span; _ } =
  let how =
    match span with
    | Every n -> [ ("bucketRoundingSeconds", number n); ("bucketMaxSpanSeconds", number n) ]
    | span -> [ ("granularity", Bson.String (List.assoc span names)); ("bucketMaxSpanSeconds", number (seconds span)) ]
  in
  Bson.Document ((("timeField", Bson.String time) :: given "metaField" (Option.map Bson.str meta)) @ how)

let options = function
  | Ordinary -> []
  | View { on; pipeline } -> [ ("viewOn", Bson.String on); ("pipeline", Array pipeline) ]
  | Capped { size; most } -> [ ("capped", Bson.Bool true); ("size", number size) ] @ given "max" (Option.map number most)
  | Clustered { name; expire_after } ->
    let index = [ ("v", Bson.Int 2); ("key", Bson.doc [ ("_id", Int 1) ]); ("name", String name); ("unique", Bool true) ] in
    ("clusteredIndex", Bson.Document index) :: expiry (Option.map long expire_after)
  | Series ({ expire_after; _ } as series) -> expiry (Option.map long expire_after) @ [ ("timeseries", measured series) ]

let whole d name = Option.bind (Bson.get d name) Num.whole

let series_of how =
  let span = span ?granularity:(Bson.get_string how "granularity") ?every:(whole how "bucketMaxSpanSeconds") ?rounding:(whole how "bucketRoundingSeconds") () in
  series ?meta:(Bson.get_string how "metaField") ~span (Option.value ~default:"" (Bson.get_string how "timeField"))

let of_options d =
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

(* ---- changing one ------------------------------------------------------------------------------------ *)

let new_expiry d was =
  match Bson.get d "expireAfterSeconds" with
  | None -> was
  | Some (String "off") -> None
  | Some (String s) ->
    Refused.refuse 72 "Invalid string value for the 'clusteredIndex::expireAfterSeconds' option. Got: '%s'. Accepted value is 'off'" s
  | Some v ->
    let seconds = Num.whole v in
    if seconds = None then
      Refused.refuse 14 "BSON field 'collMod.expireAfterSeconds' is the wrong type '%s', expected types '[string, long]'" (Schema.type_name v);
    check_expiry seconds;
    seconds

(* measurements are kept together for longer and longer, never for less *)
let new_span how was =
  let every = whole how "bucketMaxSpanSeconds" and rounding = whole how "bucketRoundingSeconds" in
  match (Bson.get_string how "granularity", every) with
  | Some name, _ -> (
    match (was, List.find_opt (fun (_, known) -> known = name) names) with
    | _, None -> Refused.refuse 2 "Enumeration value '%s' for field 'collMod.timeseries.granularity' is not a valid value." name
    | was, Some (span, _) when span = was || (was = Seconds && span = Minutes) || (was = Minutes && span = Hours) -> span
    | _ ->
      Refused.refuse 72 "Invalid transition for timeseries.granularity. Can only transition from 'seconds' to 'minutes' or 'minutes' to 'hours'.")
  | None, _ when (every = None) <> (rounding = None) ->
    Refused.refuse 72 "Timeseries 'bucketMaxSpanSeconds' and 'bucketRoundingSeconds' need to be set alongside each other"
  | None, None -> was
  | None, Some n when n < seconds was -> Refused.refuse 72 "Timeseries 'bucketMaxSpanSeconds' needs to be equal or greater to transition"
  | None, Some n -> every_of ~rounding n

let of_collections = [ "validator"; "validationLevel"; "validationAction"; "changeStreamPreAndPostImages" ]

let changed t d =
  let there name = Bson.get d name <> None in
  let only_for what = List.iter (fun name -> if there name then Refused.refuse 72 "option only supported on a %s: %s" what name) in
  let not_for what = List.iter (fun name -> if there name then Refused.refuse 72 "option not supported on a %s: %s" what name) in
  let positive = function Some n when n < 1 -> Refused.refuse 2 "BSON field 'cappedSize' value must be >= 1, actual value '%d'" n | n -> n in
  let size = positive (whole d "cappedSize") in
  if not (match t with View _ -> true | _ -> false) then only_for "view" [ "pipeline"; "viewOn" ];
  if not (match t with Series _ -> true | _ -> false) then only_for "time-series collection" [ "timeseries" ];
  match t with
  | View was ->
    not_for "view" (of_collections @ [ "index"; "expireAfterSeconds"; "cappedSize"; "cappedMax" ]);
    view ~on:(Option.value ~default:was.on (Bson.get_string d "viewOn")) (Option.value ~default:was.pipeline (Bson.get_list d "pipeline"))
  | Capped was ->
    let most = match whole d "cappedMax" with None -> was.most | most -> most in
    capped_by ("cappedSize", "cappedMax") ?most (Option.value ~default:was.size size)
  | Clustered was -> Clustered { was with expire_after = new_expiry d was.expire_after }
  | Series was ->
    not_for "time-series collection" of_collections;
    let how = Option.value ~default:(Bson.Document []) (Bson.get d "timeseries") in
    Series { was with span = new_span how was.span; expire_after = new_expiry d was.expire_after }
  | Ordinary ->
    if there "cappedSize" || there "cappedMax" then Refused.refuse 72 "Collection must be capped.";
    if there "expireAfterSeconds" then Refused.refuse 72 "'expireAfterSeconds' option is only supported on collections clustered by _id";
    Ordinary
