open Query
open Selector

let anything = And []
let nothing = Or []
let least name = "control.min." ^ name
let greatest name = "control.max." ^ name

(* what a field of the measurements is for the bucket *)
type field = Meta of string | Time | Own of string

let field (series : Kind.series) path =
  let name = Path.top path in
  if Some name = series.meta then Meta ("meta" ^ String.sub path (String.length name) (String.length path - String.length name))
  else if path = series.time then Time
  else Own path

let is_measured series path = match field series path with Own _ -> true | Meta _ | Time -> false

(* ---- whether one of its measurements can match, and whether all do ------------------------------------ *)

(* No measurement is as far from the beginning of its bucket as the span, nor from another in it. *)
let from (series : Kind.series) d = And [ Field ("_id", Gte (Bucket.first_id (Bucket.earlier d (Bucket.span series)))); Field (greatest series.time, Gte (Date d)) ]
let until (series : Kind.series) d = And [ Field ("_id", Lt (Bucket.first_id (Bucket.later d 1L))); Field (least series.time, Lte (Date d)) ]

let time_maybe series = function
  | Gt (Date d) | Gte (Date d) -> from series d
  | Lt (Date d) | Lte (Date d) -> until series d
  | Eq (Date d) -> And [ from series d; until series d ]
  | In (values, []) -> (
    match List.filter_map (function Bson.Date d -> Some d | _ -> None) (Array.to_list values) with
    | [] -> nothing
    | first :: _ as dates -> And [ from series first; until series (List.nth dates (List.length dates - 1)) ])
  | _ -> anything

let time_surely (series : Kind.series) = function
  | (Gt (Date _) | Gte (Date _)) as after -> Field (least series.time, after)
  | (Lt (Date _) | Lte (Date _)) as before -> Field (greatest series.time, before)
  | Eq (Date _ as d) -> And [ Field (least series.time, Gte d); Field (greatest series.time, Lte d) ]
  | Exists -> anything
  | _ -> nothing

(* Neither of the two is there, or they are null, if the values cannot be compared. *)
let own_maybe name c =
  let known = Bucket.can_be_compared in
  let not_all_above v = Field (least name, Not [ Gt v ]) and not_all_below v = Field (greatest name, Not [ Lt v ]) in
  match c with
  | _ when String.contains name '.' -> anything
  | Gt v when known v -> Field (greatest name, Not [ Lte v ])
  | Gte v when known v -> not_all_below v
  | Lt v when known v -> Field (least name, Not [ Gte v ])
  | Lte v when known v -> not_all_above v
  | Eq v when known v -> And [ not_all_above v; not_all_below v ]
  | In (values, []) when values <> [||] && Array.for_all known values -> And [ not_all_above values.(Array.length values - 1); not_all_below values.(0) ]
  | _ -> anything

let taken_apart path conditions = Nor [ And (List.map (fun c -> Field (path, c)) conditions) ]
let no_source = Matcher.compile (Bson.Document [])

(* What is asked of the measurements' own fields, all of it of one measurement. An index on such a field has an entry for each of them, so the planner hears of it as
   of an element of an array. For the test of a bucket it says nothing. *)
let of_one = function
  | [] -> []
  | nodes ->
    let one = Matcher.of_nodes no_source nodes in
    [ Doc { reads = Some []; test = All []; known = Some (Field ("data", Element { inner = Within (Matcher.test one); test = Matcher.matches one })) } ]

let is_own series = function Field (path, _) -> is_measured series path | _ -> false
let conjuncts = function And l -> l | node -> [ node ]

(* [own]: what is asked of the same measurement beside these *)
let rec all_maybe series ~own nodes =
  let own = List.filter (is_own series) nodes @ own in
  And (of_one own @ List.map (maybe series ~own) nodes)

and maybe series ~own = function
  | And l -> all_maybe series ~own l
  | Or l -> Or (List.map (fun node -> all_maybe series ~own (conjuncts node)) l)
  | Nor l -> Nor (List.map (surely series) l)
  | Text _ | Doc _ -> anything
  | Field (path, c) -> (
    match (field series path, c) with
    | Meta path, _ -> Field (path, c)
    | _, Not conditions -> maybe series ~own (taken_apart path conditions)
    | Time, _ -> time_maybe series c
    | Own name, _ -> own_maybe name c)

and surely series = function
  | And l -> And (List.map (surely series) l)
  | Or l -> Or (List.map (surely series) l)
  | Nor l -> Nor (List.map (maybe series ~own:[]) l)
  | Text _ | Doc _ -> nothing
  | Field (path, c) -> (
    match (field series path, c) with
    | Meta path, _ -> Field (path, c)
    | _, Not conditions -> surely series (taken_apart path conditions)
    | Time, _ -> time_surely series c
    | Own _, _ -> nothing)

let of_node of_ series selector = Matcher.of_nodes selector [ of_ series (Matcher.simplified selector) ]
let maybe = of_node (fun series node -> all_maybe series ~own:[] (conjuncts node))
let surely = of_node surely

(* ---- others that are asked of them ---------------------------------------------------------------------- *)

let around (series : Kind.series) meta time =
  let of_meta =
    match (series.meta, meta) with
    | None, _ -> []
    | Some _, Some meta -> [ Field ("meta", Eq meta) ]
    | Some _, None -> [ Field ("meta", Not [ Exists ]) ]
  in
  let earliest = Bucket.earlier time (Int64.pred (Bucket.span series)) in
  Matcher.of_nodes no_source (of_meta @ [ Field ("_id", Gte (Bucket.first_id earliest)); Field ("_id", Lt (Bucket.first_id (Bucket.later time 1L))) ])

let told : Bson.t -> Bson.t = function Binary { data; _ } as id when String.length data = 16 -> Date (Bucket.time_of id) | v -> v

let past (series : Kind.series) time filter =
  let and_those = Option.to_list (Option.map (fun filter -> Matcher.simplified (surely series filter)) filter) in
  Matcher.of_nodes no_source ([ Field ("_id", Lt (Bucket.first_id time)); Field (greatest series.time, Lt (Date time)) ] @ and_those)

(* ---- order -------------------------------------------------------------------------------------------- *)

(* All measurements of a bucket have its meta, and the time in its id is the earliest that one can have. *)
let order series sorter =
  let rec go = function
    | [] -> Some []
    | (path, way) :: rest -> (
      match field series path with
      | Meta path -> Option.map (List.cons (path, Bson.Int way)) (go rest)
      | Time -> Some [ ("_id", Bson.Int way) ]
      | Own _ -> None)
  in
  let vars = { Vars.none with collation = Sorter.collation sorter } in
  Option.map (fun fields -> Sorter.compile ~vars (Bson.Document fields)) (go (Sorter.fields sorter))

(* ---- indexes ------------------------------------------------------------------------------------------- *)

let rec about_meta series filter =
  List.concat_map
    (function
      | "$and", Bson.Array filters -> List.concat_map (about_meta series) filters
      | path, c -> ( match field series path with Meta path -> [ Bson.doc [ (path, c) ] ] | Time | Own _ -> []))
    (Bson.fields filter)

let both name way =
  match Bson.as_float way with Some up when up < 0. -> [ (greatest name, way); (least name, way) ] | _ -> [ (least name, way); (greatest name, way) ]

let keys (series : Kind.series) keys =
  let named (path, (way : Bson.t)) =
    match (field series path, way) with
    | Meta path, _ -> [ (path, way) ]
    | Time, _ -> both series.time way
    | Own name, String "2dsphere" -> [ ("data." ^ name, Bson.String "2dsphere_bucket") ]
    | Own name, _ -> both name way
  in
  Bson.Document (List.concat_map named (Bson.fields keys))

(* Where nothing can be said of the buckets it has all of them, by the time. *)
let index (series : Kind.series) (spec : Key.spec) =
  if Option.is_some spec.text then Refused.refuse 72 "Text indexes are not supported on time-series collections";
  if spec.kind = Columns then Refused.refuse 72 "Indexes of columns are not supported on time-series collections";
  (match List.filter (fun (path, _) -> snd (Wildcard.split path)) (Bson.fields (keys series spec.keys)) with
   | [] | [ _ ] -> ()
   | _ -> Refused.refuse 7246201 "Index Key can contain only one wildcard index field");
  let key (path, way) =
    match field series path with
    | Meta path -> [ (path, way) ]
    | Time -> [ ("_id", way) ]
    | Own name when snd (Wildcard.split name) || (way <> Bson.String "2dsphere" && Bson.as_float way = None) -> []
    | Own name -> [ ("data." ^ name, way) ]
  in
  let keys = match List.concat_map key (Bson.fields spec.keys) with [] -> [ (least series.time, Bson.Int 1) ] | [ ("_id", way) ] -> [ (least series.time, way) ] | keys -> keys in
  let partial = Option.bind spec.partial (fun (filter, _) -> match about_meta series filter with [] -> None | l -> Some (Bson.doc [ ("$and", Bson.array l) ])) in
  Key.spec ~sparse:spec.sparse ?partial ~options:spec.options ~hidden:spec.hidden ?collation:spec.collation ~stored:true ~name:spec.name (Document keys)
