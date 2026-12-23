open Refused
open Options
module Table = Fold.Table

type context = { vars : Vars.t; compile : vars:Vars.t -> inside:string -> ?from:string -> Bson.t list -> Pipeline.t }

let everything = Bson.Document []
let both a b = Pipeline.(together (conditions a @ conditions b))

(* ---- finding by the value at a field ----------------------------------------------------------- *)

type finder = {
  read : Bson.t -> Bson.t Seq.t;
  selector : unit -> Bson.t;
  field : string;
  values : Bson.t list -> (Bson.t -> unit) -> Bson.t -> unit;  (** which of the values that are asked for a document can be found by *)
  collation : Collation.t option;
  known : (int * Bson.t) list Table.t;  (** what there is for each value that was asked for, as the collation has it, in the order of the collection *)
}

(* All that an equality can meet at a path, and null for a document without it. *)
let equalities path _ f doc =
  ignore (Path.exists path ~open_last:true ~missing:false (fun v -> f v; false) doc);
  if Path.exists path ~open_last:true ~missing:true (fun _ -> false) doc then f Bson.Null

let finder ?(values = equalities) ?collation read selector field =
  { read; selector; field; values = values (Path.parse field); collation; known = Table.create 64 }

(* In a selector an array and a document with an operator mean something else. *)
let is_plain : Bson.t -> bool = function Array _ -> false | Document ((name, _) :: _) -> not (Bson.is_operator_key name) | _ -> true

(* what can have one of the values there *)
let having field values selector = if List.for_all is_plain values then both selector (Document [ (field, Document [ ("$in", Array values) ]) ]) else selector

(* All that is not known yet with one request. *)
let ask t keys =
  let seen = Collation.value t.collation in
  let asked = Table.create 64 in
  let is_new key = let key = seen key in (not (Table.mem t.known key || Table.mem asked key)) && (Table.add asked key (ref []); true) in
  let keys = List.filter is_new keys in
  let values = t.values keys in
  let put place doc =
    let under v =
      match Table.find_opt asked (seen v) with
      | Some { contents = (last, _) :: _ } when last = place -> ()
      | Some found -> found := (place, doc) :: !found
      | None -> ()
    in
    values under doc
  in
  if keys <> [] then Seq.iteri put (t.read (having t.field keys (t.selector ())));
  Table.iter (fun key found -> Table.replace t.known key (List.rev !found)) asked

let found t key = Table.find t.known (Collation.value t.collation key)

(* A document can have several of the keys. They must have been asked for together. *)
let found_by_any t = function
  | [ key ] -> List.map snd (found t key)
  | keys -> List.map snd (List.sort_uniq (fun (i, _) (j, _) -> Int.compare i j) (List.concat_map (found t) keys))

(* What a document looks for: an array looks for each of its elements. *)
let looks_for path doc =
  let l = ref [] in
  Path.keys path doc (function Some v when v != Path.empty -> l := v :: !l | _ -> ());
  !l

let field ?wrong : string reader = fun o at ->
  match string ?wrong o at with None | Some "" -> None | Some path -> ignore (Path.names path); Some path

(* ---- pipelines over other documents ----------------------------------------------------------------- *)

let documents ?vars e =
  if e = everything then refuse 51270 "$documents: an empty object is no array";
  let e = Expr.compile ?vars e in
  let check = function Bson.Document _ as doc -> doc | v -> refuse 40228 "$documents must have only objects, not %s" (Bson.brief v) in
  fun () -> match Expr.run e everything with Array l -> Seq.map check (List.to_seq l) | _ -> refuse 5858203 "$documents: an array is expected"

(* The collection of a stage, which is looked for before all other options are. *)
let from name spec =
  match Bson.get spec "from" with
  | None | Some Null -> None
  | Some (String from) -> check_collection name from; Some from
  | Some v -> refuse 9 "%s: 'from' must be a string, not %s" name (Schema.type_name v)

let at_once (host : Pipeline.host) from field = host.at_once (Option.value ~default:"" from) ~field

let starts_with_documents = function Bson.Document [ ("$documents", _) ] :: _ -> true | _ -> false

(* Where the documents come from, which takes a selector, and the stages that remain. *)
let source vars name collection (stages : Bson.t list) =
  match (collection, stages) with
  | Some collection, _ -> check_collection name collection; ((fun (host : Pipeline.host) ?only selector -> host.read ?only collection selector), stages)
  | None, Document [ ("$documents", e) ] :: rest ->
    let docs = documents ~vars e in
    ((fun _ ?only:_ selector -> Seq.filter (Matcher.matches (Matcher.compile ~vars selector)) (docs ())), rest)
  | None, _ -> refuse 9 "%s without a collection must have a pipeline with $documents as first stage" name

(* What the pipeline asks the collection for, but for the conditions with variables, and the rest. *)
let selector_of vars stages : (Pipeline.host -> Bson.t) * Pipeline.t =
  let near, stages = Pipeline.first stages in
  let own, stages =
    match stages with
    | { kind = Match conditions; _ } :: rest ->
      let bound, own = List.partition (mentions (List.map fst vars.Vars.named)) conditions in
      (own, match bound with [] -> rest | _ -> Pipeline.matching ~vars bound :: rest)
    | _ -> ([], stages)
  in
  ((fun host -> Pipeline.together (near host @ own)), stages)

let pipeline o = match any o "pipeline" with Some Null -> refuse 14 "a 'pipeline' must be an array, not null" | _ -> list o "pipeline"

let union context spec =
  let name = "$unionWith" in
  let collection, stages =
    match spec with
    | Bson.String collection -> (Some collection, [])
    | _ ->
      let o = read name [ "coll"; "pipeline" ] spec ~wrong:9 in
      (string o "coll", Option.value ~default:[] (pipeline o))
  in
  let read, stages = source context.vars name collection stages in
  let selector, stages = selector_of context.vars (context.compile ~vars:context.vars ~inside:name ?from:collection stages) in
  fun host (out : Flow.sink) : Flow.sink ->
    let wants = ref true in
    let push doc = wants := out.push doc; !wants in
    let finish () =
      if !wants then Flow.feed (read host (selector host)) (Pipeline.flow stages host { out with finish = ignore });
      out.finish ()
    in
    { push; finish }

(* ---- $lookup -------------------------------------------------------------------------------------------- *)

(* The condition [{$expr: {$eq: ["$field", "$$variable"]}}], the join of a pipeline: the field, and what it has to equal. *)
let equality conditions =
  let pair (field : Bson.t) e =
    match field with String s when String.length s > 1 && s.[0] = '$' && s.[1] <> '$' && Expr.fields e = Some [] -> Some (s, e) | _ -> None
  in
  let rec find : Bson.t -> (string * Bson.t) option = function
    | Document [ ("$and", Array l) ] -> List.find_map find l
    | Document [ ("$eq", Array [ a; b ]) ] -> ( match pair a b with None -> pair b a | found -> found)
    | _ -> None
  in
  List.find_map (fun condition -> Option.bind (Bson.get condition "$expr") find) conditions

let lookup context spec =
  let name = "$lookup" in
  let from = from name spec in
  if from = None && not (starts_with_documents (match Bson.get spec "pipeline" with Some (Array l) -> l | _ -> [])) then
    refuse 9 "%s without 'from' must have a pipeline with $documents as first stage" name;
  let o = read name [ "from"; "as"; "let"; "localField"; "foreignField"; "pipeline" ] spec ~wrong:9 in
  let pipeline = pipeline o in
  let as_ = need path o "as" and local = field o "localField" and foreign = field o "foreignField" in
  if Option.is_some local <> Option.is_some foreign || (local = None && pipeline = None) then
    refuse 9 "%s requires both or neither of 'localField' and 'foreignField' to be specified" name;
  let lets = document o "let" in
  if pipeline = None && lets <> None then refuse 9 "%s with a 'let' argument must also specify 'pipeline'" name;
  let { named; bind } = Options.lets ~vars:context.vars (Option.value ~default:everything lets) in
  let vars = Vars.and_ named context.vars in
  let varies = mentions (List.map fst named) in
  let pipeline = Option.value ~default:[] pipeline in
  let read, stages = source vars name from pipeline in
  let stages = context.compile ~vars ~inside:name ?from stages in
  let is_near = match stages with { kind = Near _; _ } :: _ -> true | _ -> false in
  if is_near && (from = None || local <> None) then Nearby.not_first ();
  let selector, stages = selector_of vars stages in
  let through host = function [] -> Fun.id | stages -> let flow = Pipeline.flow stages host in fun docs -> Flow.run flow (List.to_seq docs) in
  let put doc found = Path.put as_ (Array found) doc in
  let read ~asked ~by host = read host ?only:(Option.map (List.append by) (Pipeline.fields ?asked stages)) in
  (* its own $documents can be others for each document *)
  let source_varies = match pipeline with first :: _ when from = None -> varies first | _ -> false in
  let join field finder keys host =
    let rest = through host stages in
    let together docs =
      let finder = finder host in
      let docs = List.map (fun doc -> bind doc; (doc, keys doc)) docs in
      ask finder (List.concat_map snd docs);
      List.map (fun (doc, keys) -> bind doc; put doc (rest (found_by_any finder keys))) docs
    in
    if source_varies then Flow.map (fun doc -> List.hd (together [ doc ])) else Flow.batches ~most:(at_once host from field) (fun docs -> List.to_seq (together docs))
  in
  let finder ?values field ~asked host =
    finder ?values ?collation:vars.collation (read ~asked ~by:[ Path.top field ] host) (fun () -> selector host) field
  in
  let equal =
    match stages with
    | { kind = Match conditions; _ } :: _ ->
      Option.map (fun (field, e) -> (String.sub field 1 (String.length field - 1), Expr.compile (String field), Expr.compile ~vars e)) (equality conditions)
    | _ -> None
  in
  let now e = Fold.or_null (Expr.run e everything) in
  fun ~asked ->
  match (local, foreign, equal) with
  | Some local, Some foreign, _ ->
    let path = Path.parse local in
    join foreign (finder foreign ~asked) (fun doc -> match looks_for path doc with [] -> [ Null ] | keys -> keys)
  (* what is near is read bit by bit until there is enough of it, for each document anew *)
  | _ when is_near && varies (Array pipeline) ->
    let near host = let selector = selector host in read ~asked ~by:[] host (match equal with Some (field, _, e) -> having field [ now e ] selector | None -> selector) in
    fun host -> let flow = Pipeline.flow stages host in Flow.map (fun doc -> bind doc; put doc (Flow.run flow (near host)))
  | _, _, Some (field, value, e) ->
    let values f doc = f (Fold.or_null (Expr.run value doc)) in
    join field (finder ~values:(fun _ _ -> values) field ~asked) (fun _ -> [ now e ])
  | _ ->
    let rec split fixed = function
      | (stage : Pipeline.stage) :: rest when not (varies stage.spec) -> split (stage :: fixed) rest
      | rest -> (List.rev fixed, rest)
    in
    let fixed, rest = split [] stages in
    fun host out ->
      let begin_ () = Flow.run (Pipeline.flow fixed host) (read ~asked ~by:[] host (selector host)) and rest = through host rest in
      let once = lazy (begin_ ()) in
      Flow.map (fun doc -> bind doc; put doc (rest (if source_varies then begin_ () else Lazy.force once))) out

(* ---- $graphLookup ------------------------------------------------------------------------------------------- *)

(* The way of one document through the others. *)
type walk = { doc : Bson.t; seen : unit Table.t; asked : unit Table.t; mutable found : Bson.t list; mutable keys : Bson.t list }

let is_new collation table key = let key = Collation.value collation key in (not (Table.mem table key)) && (Table.add table key (); true)

(* No key leads to a document without the field, not even null. A pattern leads to the texts that it matches, as in [$in]. *)
let ways_in path keys =
  let pattern : Bson.t -> _ = function Regex _ as key -> Some (key, Matcher.compile (Document [ (Path.to_string path, key) ])) | _ -> None in
  let patterns = List.filter_map pattern keys in
  fun f doc ->
    if Path.exists path ~open_last:false ~missing:false (Fun.const true) doc then begin
      equalities path keys f doc;
      List.iter (fun (key, matcher) -> if Matcher.matches matcher doc then f key) patterns
    end

let graph context spec =
  let name = "$graphLookup" in
  let known = [ "from"; "startWith"; "connectFromField"; "connectToField"; "as"; "maxDepth"; "depthField"; "restrictSearchWithMatch" ] in
  let from = match from name spec with Some from -> from | None -> refuse 9 "%s needs 'from'" name in
  let o = read name known spec ~wrong:9 ~unknown:40104 in
  let needed at = need ~missing:40105 (field ~wrong:40103) o at in
  let as_ = Path.names (needed "as") and out = Path.parse (needed "connectFromField") and into = needed "connectToField" in
  let start = Expr.compile ~vars:context.vars (need ~missing:40105 any o "startWith") in
  let depth_field = path ~wrong:40103 o "depthField" in
  let max_depth =
    match number ~wrong:40100 o "maxDepth" with
    | None -> max_int
    | Some v when Option.fold ~none:false ~some:(fun depth -> depth <= -1.) (Bson.as_float v) ->
      refuse 40101 "maxDepth requires a nonnegative argument, found: %s" (Bson.to_string v)
    | Some (Float 0x1p63) -> max_int
    | Some v -> ( match Num.to_int64 v with Some n -> Num.clamp n | None -> refuse 40102 "maxDepth could not be represented as a long long: %s" (Bson.to_string v))
  in
  let restriction = Option.value ~default:everything (document ~wrong:40185 o "restrictSearchWithMatch") in
  let restricts = selector ~vars:context.vars restriction and is_bound = mentions (List.map fst context.vars.named) restriction in
  (* a collection knows nothing of variables *)
  let read ~asked (host : Pipeline.host) selector =
    let ways = [ "_id"; Path.top into; Path.top (Path.to_string out) ] in
    let only = Option.bind asked (fun asked -> Option.map (List.append (ways @ asked)) (if is_bound then Matcher.fields restricts else Some [])) in
    let found = host.read ?only from selector in
    if is_bound then Seq.filter (Matcher.matches restricts) found else found
  in
  let selector () = if is_bound then everything else restriction in
  let found_at level doc = match depth_field with None -> doc | Some field -> Path.put field (Int64 (Int64.of_int level)) doc in
  let collation = context.vars.collation in
  let turns = ref 0 in
  let step finder level walk =
    let take keys (_, doc) =
      incr turns;
      Pace.at !turns;
      (* two documents are not the same because a collation takes their _ids for equal *)
      if is_new None walk.seen (Option.value ~default:doc (Bson.get doc "_id")) then begin
        walk.found <- found_at level doc :: walk.found;
        List.rev_append (List.filter (is_new collation walk.asked) (looks_for out doc)) keys
      end
      else keys
    in
    walk.keys <- List.fold_left (fun keys key -> List.fold_left take keys (found finder key)) [] walk.keys
  in
  let from_all finder docs =
    let set_out doc =
      let keys = match Expr.run start doc with Array l -> l | v -> if v == Fold.missing then [] else [ v ] in
      let asked = Table.create 8 in
      { doc; seen = Table.create 8; asked; found = []; keys = List.filter (is_new collation asked) keys }
    in
    let rec go level walks =
      if level <= max_depth && walks <> [] then begin
        ask finder (List.concat_map (fun walk -> walk.keys) walks);
        List.iter (step finder level) walks;
        go (level + 1) (List.filter (fun walk -> walk.keys <> []) walks)
      end
    in
    let walks = List.map set_out docs in
    go 0 walks;
    Seq.map (fun walk -> Path.put as_ (Array (List.rev walk.found)) walk.doc) (List.to_seq walks)
  in
  fun ~asked host -> Flow.batches ~most:(at_once host (Some from) into) (fun docs -> from_all (finder ~values:ways_in ?collation (read ~asked host) selector into) docs)
