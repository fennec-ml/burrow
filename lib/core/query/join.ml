open Refused
open Options
module Table = Fold.Table

type context = { vars : Vars.t; compile : vars:Vars.t -> inside:string -> ?from:string -> Bson.t list -> Pipeline.t }

let everything = Bson.Document []

(* ---- finding by the value at a field ----------------------------------------------------------- *)

type finder = {
  run : Bson.t list -> Flow.sink -> unit;  (** gives the documents that meet these conditions *)
  field : string;
  is_plain : Bson.t -> bool;  (** whether it is meant as it is where a selector has it behind [$in] *)
  values : Bson.t list -> (Bson.t -> unit) -> Bson.t -> unit;  (** which of the values that are asked for a document can be found by *)
  collation : Collation.t option;
  known : (int * Bson.t) list Table.t;  (** what there is for each value that was asked for, as the collation has it, in the order of the collection *)
  held : Held.t;  (** how much that is *)
}

(* All that an equality can meet at a path, and null for a document without it. *)
let equalities path _ f doc =
  ignore (Path.exists path ~open_last:true ~missing:false (fun v -> f v; false) doc);
  if Path.exists path ~open_last:true ~missing:true (fun _ -> false) doc then f Bson.Null

(* a document with an operator asks for something else *)
let is_value : Bson.t -> bool = function Document ((name, _) :: _) -> not (Bson.is_operator_key name) | _ -> true
let is_plain : Bson.t -> bool = function Regex _ -> false | v -> is_value v

(* that one of these is there *)
let having ?(is_plain = is_plain) field keys : Bson.t =
  let is operator v = Bson.Document [ (field, Document [ (operator, v) ]) ] in
  let plain, others = List.partition is_plain keys in
  if others = [] then is "$in" (Array plain) else Document [ ("$or", Array (is "$in" (Array plain) :: List.map (is "$eq") others)) ]

(* All that is not known yet with one request. *)
let ask t keys =
  let seen = Collation.value t.collation in
  let asked = Table.create 64 in
  let is_new key = let key = seen key in (not (Table.mem t.known key || Table.mem asked key)) && (Table.add asked key (ref []); true) in
  let keys = List.filter is_new keys in
  let values = t.values keys and n = ref 0 in
  let push doc =
    let place = !n in
    let under v =
      match Table.find_opt asked (seen v) with
      | Some { contents = (last, _) :: _ } when last = place -> ()
      | Some found -> found := (place, doc) :: !found
      | None -> ()
    in
    values under doc;
    incr n;
    Held.add t.held doc;
    Held.fits t.held
  in
  if keys <> [] then t.run [ having ~is_plain:t.is_plain t.field keys ] { push; finish = ignore };
  Held.check t.held;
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

(* and one without the field looks for null *)
let wanted path doc = match looks_for path doc with [] -> [ Bson.Null ] | keys -> keys
let who_has field keys = having field keys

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

let starts_with_documents = function Bson.Document [ ("$documents", _) ] :: _ -> true | _ -> false

(* What the variables are now is what they are for as long as a pipeline runs. *)
let now vars = { vars with Vars.fixed = true }

(* Where the documents come from, which run through stages as {!Pipeline.host.run} has it, and the stages that remain. *)
let source vars name collection (stages : Bson.t list) =
  match (collection, stages) with
  | Some collection, _ -> check_collection name collection; ((fun (host : Pipeline.host) -> host.run ~vars:(now vars) collection), stages)
  | None, Document [ ("$documents", e) ] :: rest -> let docs = documents ~vars e in ((fun host -> Pipeline.over host docs ~vars:(now vars)), rest)
  | None, _ -> refuse 9 "%s without a collection must have a pipeline with $documents as first stage" name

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
  let run, stages = source context.vars name collection stages in
  let stages = context.compile ~vars:context.vars ~inside:name ?from:collection stages in
  fun ~asked host (out : Flow.sink) : Flow.sink ->
    let wants = ref true in
    let push doc = wants := out.push doc; !wants and run = run host in
    let finish () =
      if !wants then run ?asked [] stages { push; finish = ignore };
      out.finish ()
    in
    { push; finish }

(* ---- $lookup -------------------------------------------------------------------------------------------- *)

(* By what a document finds others: one of these keys has to be at a field of theirs, and [values] says which of them a document has.
   [None]: that cannot be said, and is for the pipeline to refuse. *)
type by = { field : string; keys : Bson.t -> Bson.t list option; values : Bson.t list -> (Bson.t -> unit) -> Bson.t -> unit; is_said : bool  (** by the pipeline itself *) }

let by_fields local foreign =
  let path = Path.parse local in
  let keys doc = Some (wanted path doc) in
  { field = foreign; keys; values = equalities (Path.parse foreign); is_said = false }

(* What the conditions compare with something that is known before a document is looked at, and is another value for each one that looks for others. *)
let comparisons conditions =
  let known e = if Expr.fields e = Some [] && is_steady e then Some e else None in
  let rec of_ : _ Comparison.t -> _ = function All l -> List.concat_map of_ l | Compares (path, sign, e) -> [ (path, sign, e) ] | Any _ | Other _ -> [] in
  List.concat_map (fun condition -> Option.fold ~none:[] ~some:(fun e -> of_ (Comparison.read known e)) (Bson.get condition "$expr")) conditions

let by_comparison ~vars (field, (sign : Comparison.sign), e) =
  let e = Expr.compile ~vars e and at_field = Expr.compile (Bson.String ("$" ^ field)) in
  (* a path through an array gives one with what is in it, which no document has anywhere *)
  let is_somewhere = function Bson.Array _ -> not (String.contains field '.') | _ -> true in
  let keys_in keys _ = match keys (Expr.run e everything) with Some keys when List.for_all is_somewhere keys -> Some keys | _ -> None in
  let by keys = Some { field; keys = keys_in keys; values = (fun _ f doc -> f (Fold.or_null (Expr.run at_field doc))); is_said = true } in
  match sign with
  | Equal -> by (fun v -> Some [ Fold.or_null v ])
  | Among -> by (function Bson.Array l -> Some l | _ -> None)
  | Different | Less | At_most | More | At_least -> None

(* Of so many documents some can be needed again for the next ones. *)
let few = 20_000

(* a list of documents that others have as well *)
let listed = 24
let hold held docs = Held.also held (listed * List.length docs); docs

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
  let pipeline = Option.value ~default:[] pipeline in
  let run, stages = source vars name from pipeline in
  let stages = context.compile ~vars ~inside:name ?from stages in
  let is_near = match stages with { kind = Near _; _ } :: _ -> true | _ -> false in
  let is_by_text = match stages with { kind = Match { conditions; _ }; _ } :: _ -> List.exists Text_index.is_asked_in conditions | _ -> false in
  if from = None || local <> None then if is_near then Nearby.not_first () else if is_by_text then Text_index.not_first ();
  let ours = Vars.make named in
  let varies spec = mentions ours spec || not (is_steady spec) in
  (* its own $documents can be others for each document *)
  let source_varies = match pipeline with first :: _ when from = None -> varies first | _ -> false in
  let bound, own, rest =
    match stages with
    | { kind = Match { conditions; _ }; _ } :: rest -> let bound, own = List.partition varies conditions in (bound, own, rest)
    | _ -> ([], [], stages)
  in
  let matching = function [] -> [] | conditions -> [ Pipeline.matching ~vars conditions ] in
  let behind = matching bound @ rest in
  let compared = comparisons bound in
  let joined = match (local, foreign) with Some local, Some foreign -> [ by_fields local foreign ] | _ -> List.filter_map (by_comparison ~vars) compared in
  let put doc found = Path.put as_ (Array found) doc in
  (* all that an answer depends on *)
  let question keys =
    let value (name, v) = if !v == Fold.missing then None else Some (name, !v) in
    Answers.question (Document (("", Array (Option.value ~default:[] keys)) :: List.filter_map value named))
  in
  fun ~asked host ->
    let run = run host and view = Option.fold ~none:[] ~some:host.view from and are_steady = Pipeline.are_steady host in
    let through = function [] -> Fun.id | stages -> let flow = Pipeline.flow stages host in fun docs -> Flow.run flow (List.to_seq docs) in
    let answers () = Answers.make ~keeps:(are_steady (view @ pipeline) && not (List.exists calls_functions (view @ pipeline))) in
    (* each asks for its own, with all that is known of it *)
    let alone ?by () =
      let answers = answers () and conditions = match by with Some by -> List.map (having by.field) | None -> Fun.const [] in
      fun doc ->
        bind doc;
        let keys = Option.bind by (fun by -> by.keys doc) in
        put doc (Answers.or_ask answers (question keys) (fun () -> Flow.all (run ?asked (conditions (Option.to_list keys)) stages)))
    in
    (* what does not depend on the documents is found once *)
    let once () =
      let stays (stage : Pipeline.stage) = let spec = Bson.Document [ (stage.name, stage.spec) ] in (not (varies spec)) && are_steady [ spec ] in
      let rec split fixed = function stage :: rest when stays stage -> split (stage :: fixed) rest | rest -> (List.rev fixed, rest) in
      let fixed, others = split [] (matching own @ behind) in
      let kept give = if others = [] then Some (Flow.all give) else Flow.some ~most:few give in
      let found = lazy (kept (run ?asked:(Pipeline.paths ?asked others) [] fixed)) in
      let rest = through others and alone = alone () in
      fun doc -> match Lazy.force found with Some docs -> bind doc; put doc (rest docs) | None -> alone doc
    in
    (* what is known of a document before any other is asked for *)
    let known by answers doc = bind doc; Option.map (put doc) (Answers.find answers (question (by.keys doc))) in
    (* and several with one request *)
    let together by =
      let rest = through behind and asked_of_all = Option.map (List.cons by.field) (Pipeline.paths ?asked behind) in
      let find conditions = run ?asked:asked_of_all (conditions @ own) [] and alone = alone () and answers = answers () in
      let all held docs =
        let look doc = bind doc; let keys = by.keys doc in let question = question keys in (doc, keys, question, Answers.find answers question) in
        let looking = List.map look docs in
        let finder = { run = find; field = by.field; is_plain; values = by.values; collation = vars.collation; known = Table.create 64; held } in
        ask finder (List.concat_map (function _, Some keys, _, None -> keys | _ -> []) looking);
        let answer (doc, keys, question, known) =
          match (known, keys) with
          | Some found, _ -> put doc found
          | None, Some keys -> put doc (Answers.or_ask answers question (fun () -> bind doc; hold held (rest (found_by_any finder keys))))
          | None, None -> alone doc
        in
        List.map answer looking
      in
      (known by answers, all)
    in
    (* or each value once, where an index leads to who has it *)
    let by_value by ~alone { Pipeline.at_once; find } =
      let rest = through behind and alone = lazy (alone ()) in
      (* the first one is often the only one, and what it has found is not kept before there is another *)
      let first = ref None and answers = lazy (answers ()) in
      let look doc =
        bind doc;
        let keys = by.keys doc in
        let question = question keys in
        (doc, keys, question, Answers.find (Lazy.force answers) question)
      in
      let asks = function _, Some keys, _, None -> keys | _ -> [] in
      let answer (doc, _, question, known) found =
        match (known, found) with
        | Some found, _ -> put doc found
        | None, Some found -> put doc (Answers.or_ask (Lazy.force answers) question (fun () -> bind doc; rest found))
        | None, None -> Lazy.force alone doc
      in
      let all docs =
        Option.iter (fun (question, found) -> ignore (Answers.or_ask (Lazy.force answers) (question ()) (Fun.const found))) !first;
        first := None;
        let looking = List.map look docs in
        List.map2 answer looking (find (List.map asks looking))
      in
      let one doc =
        bind doc;
        let keys = by.keys doc in
        match find [ Option.value ~default:[] keys ] with
        | [ Some found ] ->
          let found = rest found in
          first := Some ((fun () -> bind doc; question keys), found);
          put doc found
        | _ -> Lazy.force alone doc
      in
      let begun = ref false in
      let known doc = if Lazy.is_val answers then known by (Lazy.force answers) doc else None in
      Flow.batches ~known ~size:at_once (function [ doc ] when not !begun -> begun := true; [ one doc ] | docs -> all docs)
    in
    let indexes = Option.fold ~none:[] ~some:host.indexes from and is_the_same = are_steady view && not source_varies in
    let is_led by = List.exists (Key.leads_to ?collation:vars.collation by.field) indexes in
    let has_path by = (not by.is_said) && List.exists (Key.has_path ?collation:vars.collation by.field) indexes in
    (* what an index on [$**] does not find is looked for once for all of them *)
    let by_path by =
      let known, together = together by and alone = alone ~by () in
      let is_found doc = match by.keys doc with Some keys -> List.for_all Wildcard.is_found keys | None -> false in
      let all held docs =
        let docs = List.map (fun doc -> (doc, is_found doc)) docs in
        let others = ref (together held (List.filter_map (fun (doc, is_found) -> if is_found then None else Some doc) docs)) in
        let next () = match !others with doc :: rest -> others := rest; doc | [] -> assert false in
        List.map (fun (doc, is_found) -> if is_found then alone doc else next ()) docs
      in
      ((fun doc -> if is_found doc then None else known doc), all)
    in
    (* An index can do more for one alone: it counts, has them in an order, ends with the first ones, or knows more than one value of what is looked for. *)
    let needs_all = List.for_all (fun (stage : Pipeline.stage) -> match stage.kind with Match _ | Change _ | Unwind _ | Join _ -> true | _ -> false) rest in
    let is_all_there_is by = by.field = "_id" || List.compare_length_with compared (Bool.to_int by.is_said) = 0 in
    match joined with
    | by :: _ when is_the_same && not (List.exists is_led joined) ->
      fun out ->
        let known, all = if has_path by then by_path by else together by in
        Flow.together ~known ~most:4096 all out
    | _ :: _ when is_the_same && needs_all && List.exists (fun by -> is_led by && is_all_there_is by) joined ->
      fun out ->
        let by = List.find (fun by -> is_led by && is_all_there_is by) joined in
        let alone = alone ?by:(if by.is_said then None else Some by) in
        let together = host.by_value ~vars:(now vars) (Option.get from) ~at:by.field ?asked:(Pipeline.paths ?asked behind) own in
        (match together with Some those -> by_value by ~alone those | None -> Flow.map (alone ())) out
    | [] when is_the_same && not (compared <> [] || (is_near && varies (Array pipeline))) -> fun out -> Flow.map (once ()) out
    | _ -> fun out -> Flow.map (alone ?by:(List.find_opt (fun by -> not by.is_said) joined) ()) out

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
  let start = Expr.compile ~vars:context.vars ~late:true (need ~missing:40105 any o "startWith") in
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
  if Text_index.is_asked_in restriction then refuse 2 "$text is not allowed in this context";
  ignore (selector ~vars:context.vars restriction);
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
        Held.also finder.held (if depth_field = None then listed else 10 * listed);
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
    List.map (fun walk -> Path.put as_ (Array (List.rev walk.found)) walk.doc) walks
  in
  fun ~asked host ->
    let run = host.Pipeline.run ~vars:{ (now context.vars) with meta = [] } from and ways = [ "_id"; Path.top into; Path.top (Path.to_string out) ] in
    let run conditions = run ?asked:(Option.map (List.append ways) asked) (conditions @ Pipeline.conditions restriction) [] in
    let finder held = { run; field = into; is_plain = is_value; values = ways_in (Path.parse into); collation; known = Table.create 64; held } in
    let is_led index = Key.leads_to ?collation into index || Key.has_path ?collation into index in
    let most = if List.exists is_led (host.indexes from) then 256 else 4096 in
    Flow.together ~most (fun held docs -> from_all (finder held) docs)
