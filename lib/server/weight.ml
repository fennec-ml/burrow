open Burrow
open Query

let fields = Fields.[ ("dataSize", Text); ("keyPattern", Object); ("min", Object); ("max", Object); ("maxSize", Number); ("maxObjects", Number); ("estimate", Truth) ]

(* ---- which part ----------------------------------------------------------------------------------------------- *)

type part = { index : string; min : Bson.t; max : Bson.t }

(* what a bound says of the first fields holds for all that comes behind *)
let whole (spec : Key.spec) bound =
  let rec go given keys =
    match (given, keys) with
    | [], rest -> List.map (fun (name, _) -> (name, Bson.Min_key)) rest
    | (name, v) :: given, (key, _) :: keys when name = key -> (name, v) :: go given keys
    | _ -> Refused.refuse 16634 "field names of bound %s do not match those of keyPattern %s" (Shown.value bound) (Shown.value spec.keys)
  in
  Bson.Document (go (Bson.fields bound) (Bson.fields spec.keys))

let rec begins_with pattern keys =
  match (pattern, keys) with
  | [], _ -> true
  | (a, v) :: pattern, (b, w) :: keys -> a = b && Bson.equal v w && begins_with pattern keys
  | _ :: _, [] -> false

let on_id c = match Engine.kind c with Clustered { name; _ } -> Key.spec ~name Key.id.keys | _ -> Key.id

let part (ask : Ask.t) c =
  let given = Fields.object_opt ask.cmd in
  match (given "min", given "max") with
  | None, None -> None
  | Some _, None -> Refused.refuse 2 "Max must be set if min is set."
  | None, Some _ -> Refused.refuse 2 "Max must not be set if min is not set."
  | Some min, Some max -> (
    let upwards = Bson.Document (List.map (fun (name, _) -> (name, Bson.Int 1)) (Bson.fields min)) in
    let pattern = Bson.fields (Option.value ~default:upwards (given "keyPattern")) in
    match List.find_opt (fun (spec : Key.spec) -> begins_with pattern (Bson.fields spec.keys)) (on_id c :: Engine.indexes c) with
    | Some spec -> Some { index = spec.name; min = whole spec min; max = whole spec max }
    | None -> Refused.refuse 96 "Couldn't find valid index containing key pattern")

(* ---- how much it is -------------------------------------------------------------------------------------------- *)

type counted = { bytes : int; objects : int; reached : bool }

let nothing = { bytes = 0; objects = 0; reached = false }

(* It ends with the first document that is too much, and counts that as well. *)
let count (ask : Ask.t) e c part =
  let most name = match Fields.number ask.cmd name with Some n when n > 0 -> n | _ -> max_int in
  let most_bytes = most "maxSize" and most_objects = most "maxObjects" and given f = Option.map f part in
  let cursor = Engine.cursor e ?hint:(given (fun p -> p.index)) ?min:(given (fun p -> p.min)) ?max:(given (fun p -> p.max)) c (Bson.Document []) in
  let add counted document =
    if counted.reached then counted
    else
      let bytes = counted.bytes + String.length document and objects = counted.objects + 1 in
      { bytes; objects; reached = bytes > most_bytes || objects > most_objects }
  in
  let rec go counted =
    match if counted.reached then [] else Engine.next_encoded ~pace:(Ask.pace ask) cursor ~docs:1000 ~bytes:Batches.most_bytes with
    | [] -> counted
    | documents -> go (List.fold_left add counted documents)
  in
  go nothing

let of_all (sizes : Engine.sizes) = { nothing with bytes = sizes.weight; objects = sizes.documents }

(* the whole name stands in it, as in {dataSize: "shop.orders"} *)
let run (ask : Ask.t) =
  let start = Unix.gettimeofday () and ns = Option.value ~default:"" (Fields.text ask.cmd ask.name) in
  let ask, name =
    match String.index_opt ns '.' with
    | Some i when i > 0 && i < String.length ns - 1 -> ({ ask with db = String.sub ns 0 i }, String.sub ns (i + 1) (String.length ns - i - 1))
    | _ -> Refused.refuse 73 "Namespace %s is not a valid collection name" ns
  in
  let long n = Bson.Int64 (Int64.of_int n) in
  let answer ?estimate { bytes; objects; reached } =
    [ ("size", long bytes); ("numObjects", long objects); ("millis", long (int_of_float ((Unix.gettimeofday () -. start) *. 1000.))) ]
    @ Option.fold ~none:[] ~some:(fun estimate -> [ ("estimate", Bson.Bool estimate) ]) estimate
    @ if reached then [ ("maxReached", Bson.Bool true) ] else []
  in
  let is_whole = not (List.exists (Fields.there ask.cmd) [ "min"; "max"; "maxSize"; "maxObjects" ]) and may_estimate = Fields.flag ask.cmd "estimate" in
  Answer.values
    (match (Sizes.of_ ask name, Ask.existing ask name) with
     | None, _ -> answer nothing
     | Some { sizes; _ }, Some (e, c) when (not is_whole) || not (sizes.exact || may_estimate) -> answer ~estimate:false (count ask e c (part ask c))
     | Some { sizes; _ }, _ -> answer ~estimate:may_estimate (of_all sizes))
