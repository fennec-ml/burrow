open Refused
open Options

let name = "$geoNear"
let not_first () = refuse 40603 "%s was not the first stage in the pipeline after optimization. Is optimization disabled or inhibited?" name

let check_place ~behind (stages : Pipeline.t) =
  let is_one (stage : Pipeline.stage) = match stage.kind with Near _ -> true | _ -> false in
  if List.exists is_one (match stages with _ :: later when not behind -> later | _ -> stages) then not_first ()

let no_collection ns = refuse 26 "%s needs a collection to run, but %s does not exist" name ns
let known = [ "near"; "distanceField"; "spherical"; "maxDistance"; "minDistance"; "query"; "distanceMultiplier"; "includeLocs"; "key"; "uniqueDocs" ]
let retired = [ ("limit", 50858); ("num", 50857); ("start", 50856) ]

(* The field of the only index of places, of which one on the plane goes first. *)
let only_place (indexes : Key.spec list) =
  let places kind = List.concat_map (fun (i : Key.spec) -> List.filter (fun (f : Key.field) -> f.is_place && i.kind = kind && not i.hidden) i.fields) indexes in
  let one kind = function [ (f : Key.field) ] -> f.name | _ -> refuse 27 "There is more than one %s index; unsure which to use for %s" kind name in
  match (places Plane, places Sphere) with
  | [], [] -> refuse 27 "%s requires a 2d or 2dsphere index, but none were found" name
  | [], l -> one "2dsphere" l
  | l, _ -> one "2d" l

(* A mongod looks at each measurement and leaves it to a [$match] which ones are meant. *)
let check_measurements ~is_measured spec =
  let given option = match Bson.get spec option with None | Some (Document []) -> false | Some _ -> true in
  match Bson.get_string spec "key" with
  | None -> refuse 5892921 "Must specify 'key' option for %s on a time-series collection" name
  | Some _ when given "query" -> refuse 1938439 "Must not specify 'query' for %s on a time-series collection; use $match instead" name
  | Some key -> if given "includeLocs" && is_measured key then refuse 5860208 "%s 'includeLocs' is not supported on time-series metrics" name

(* ---- from where ---------------------------------------------------------------------------------------- *)

let limit option v =
  match Bson.as_float v with
  | Some d when d >= 0. -> ("$" ^ option, v)
  | Some _ -> refuse 2 "%s must be nonnegative" option
  | None -> refuse 14 "%s must be a number" option

(* The operator that asks for the same, and what it means, as long as the variables have the values of now. *)
let start vars o =
  let near =
    match Option.map (constant ~vars 5860402) (any o "near") with
    | Some ((Document _ | Array _) as near) -> near
    | Some _ -> refuse 5860401 "%s requires near argument to be a GeoJSON object or a legacy point(array)" name
    | None -> refuse 5860400 "%s requires a 'near' argument" name
  in
  let limits = List.filter_map (fun (option, code) -> Option.map (fun e -> limit option (constant ~vars code e)) (any o option)) [ ("minDistance", 7555701); ("maxDistance", 7555702) ] in
  let operator = ((if Option.fold ~none:false ~some:Expr.truthy (any o "spherical") then "$nearSphere" else "$near"), near) in
  (operator, Geo.centre ~all:limits operator)

(* From where to where it is worth looking if this is asked of the distances afterwards. *)
let within ~vars ~distance ~times (centre : Geo.centre) asked =
  let far v = Option.bind (Bson.as_float v) (fun d -> if Float.is_nan d then None else Some (d /. times)) in
  let from least v = Option.fold ~none:least ~some:(Float.max least) (far v) in
  let until most v = Option.fold ~none:most ~some:(fun d -> Float.max 0. (Float.min most d)) (far v) in
  let rec narrow (least, most) node = List.fold_left narrow_one (least, most) (Facts.conjuncts node)
  and narrow_one (least, most) : Selector.node -> _ = function
    | Field (field, (Gt v | Gte v)) when field = distance -> (from least v, most)
    | Field (field, (Lt v | Lte v)) when field = distance -> (least, until most v)
    | Field (field, Eq v) when field = distance -> (from least v, until most v)
    (* the next page: behind that distance, or as far away and with a greater _id *)
    | Or (first :: others) ->
      let widest (least, most) (least', most') = (Float.min least least', Float.max most most') in
      List.fold_left (fun all node -> widest all (narrow (least, most) node)) (narrow (least, most) first) others
    | _ -> (least, most)
  in
  if times = 0. || asked = [] then (centre.min, centre.max) else narrow (centre.min, centre.max) (Matcher.node (Matcher.compile ~vars (Pipeline.together asked)))

(* ---- the stages ---------------------------------------------------------------------------------------------- *)

let stages ~vars ~wanted ~indexes spec : Pipeline.t =
  List.iter (fun (option, code) -> if Bson.get spec option <> None then refuse code "%s no longer supports the '%s' parameter" name option) retired;
  let o = read name known spec ~wrong:10065 ~unknown:2 in
  let start = if mentions vars spec then fun () -> start vars o else Fun.const (start vars o) in
  let times =
    match Option.bind (number o "distanceMultiplier") Bson.as_float with
    | None -> 1.
    | Some f when f >= 0. -> f
    | Some _ -> refuse 2 "distanceMultiplier must be nonnegative"
  in
  let distance = path ~wrong:16606 o "distanceField" and place = path ~wrong:16607 o "includeLocs" in
  let key = Option.map (function "" -> refuse 2 "%s parameter 'key' cannot be the empty string" name | key -> String.concat "." (Path.names key)) (string o "key") in
  let query = Option.value ~default:Pipeline.everything (document o "query") in
  ignore (selector ~vars query);
  let field host = match key with Some key -> key | None -> only_place (indexes host) in
  let find host ~asked =
    let (operator, near), centre = start () in
    let least, most = match distance with Some names -> within ~vars ~distance:(String.concat "." names) ~times centre asked | None -> (centre.min, centre.max) in
    Bson.doc [ (field host, Bson.doc [ (operator, near); ("$minDistance", Float least); ("$maxDistance", Float most) ]) ]
  in
  (* what is given to it lies there in no order *)
  let in_order host =
    let at = Path.parse (field host) in
    Flow.gather (fun () ->
        let _, centre = start () and found = ref [] in
        let add doc = let d, _ = Geo.nearest centre at doc in if Geo.is_in_range centre d then found := (d, doc) :: !found in
        { add; result = (fun () -> Seq.map snd (List.to_seq (List.stable_sort (fun (a, _) (b, _) -> Float.compare a b) (List.rev !found)))) })
  in
  (* Who found them may have measured the last bits in another way, and still none is said to be nearer than the one before. *)
  let tell host =
    let at = Path.parse (field host) and set names v doc = match names with None -> doc | Some names -> Path.put names v doc in
    fun out ->
      let _, centre = start () and last = ref 0. in
      Flow.map
        (fun doc ->
          let d, v = Geo.nearest centre at doc in
          last := Float.max d !last;
          let beside = List.filter (fun (name, _) -> List.mem name wanted) [ ("geoNearDistance", Bson.Float !last); ("geoNearPoint", v) ] in
          Scored.set beside (set place v (set distance (Bson.Float (!last *. times)) doc)))
        out
  in
  let tops = List.filter_map (Option.map List.hd) [ distance; place ] in
  let fate field : Projection.fate = if List.mem (Some [ field ]) [ distance; place ] then Goes else if List.mem field tops then Changes else Stays in
  let reads = match field Pipeline.nobody with field -> Some [ field ] | exception Refused _ -> None in
  let found = { Pipeline.name; spec; kind = Near find; reads; fate = Fun.const Projection.Stays; flow = in_order } in
  let told = { found with kind = Change None; fate; flow = tell } in
  found :: Pipeline.matching ~vars (Pipeline.conditions query) :: (if tops = [] && wanted = [] then [] else [ told ])
