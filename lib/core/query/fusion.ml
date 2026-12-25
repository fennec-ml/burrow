open Refused

type kind = Ranks | Scores
type context = { vars : Vars.t; from : string; compile : first:bool -> asked:Bson.t -> Bson.t list -> Pipeline.t * (string * Vars.known) list }

(* ---- what it is given ------------------------------------------------------------------------------- *)

let kind = function "$rankFusion" -> Some Ranks | "$scoreFusion" -> Some Scores | _ -> None
let is_one : Bson.t -> bool = function Document [ (name, _) ] -> kind name <> None | _ -> false

let options =
  let open Declared in
  let of_ input combination = make ~needed:[ "input" ] [ ("input", Part input); ("combination", Part combination); ("scoreDetails", Flag) ] in
  let pipelines = ("pipelines", Object) and weights = ("weights", Object) in
  let ranks = of_ (make ~needed:[ "pipelines" ] [ pipelines ]) (make ~needed:[ "weights" ] [ weights ]) in
  let ways = [ ("method", One_of [ "avg"; "expression" ]); ("expression", Any) ] in
  let scores = of_ (make ~needed:[ "normalization"; "pipelines" ] [ pipelines; ("normalization", One_of Scoring.kinds) ]) (make (weights :: ways)) in
  function Ranks -> ranks | Scores -> scores

let stages_of : Bson.t -> Bson.t list = function Array l -> l | _ -> []
let pipelines spec = List.map (fun (name, stages) -> (name, stages_of stages)) (Bson.fields (Declared.object_ (Declared.object_ spec "input") "pipelines"))

(* What such a stage is given has the right shape, and there is a stage for each name in it. *)
let rec look stage =
  let name, spec = Stage.of_spec stage in
  let wrong what = refuse 14 "Error parsing $rankFusion/$scoreFusion.input.pipelines :: caused by :: %s" what in
  let check_shape : string * Bson.t -> _ = function
    | _, Array l -> List.iter (function Bson.Document _ -> () | _ -> wrong "Each element of the 'pipeline' array must be an object") l
    | _ -> wrong "A pipeline must be an array of objects"
  in
  let check kind =
    (match spec with Document _ -> () | _ -> refuse 9 "%s must take a nested object but found: %s: %s" name name (Message.value spec));
    Declared.check_all (options kind) name spec;
    List.iter check_shape (Bson.fields (Declared.object_ (Declared.object_ spec "input") "pipelines"));
    let pipelines = pipelines spec in
    List.iter (fun (_, stages) -> List.iter (fun stage -> ignore (look stage)) stages) pipelines;
    if pipelines = [] then refuse 2 "A hybrid scoring stage should be run with at least one pipeline."
  in
  Option.iter check (kind name);
  (name, spec)

let rec check_place ~first i (name, spec) =
  if kind name <> None then begin
    if i <> first then refuse 10170100 "$rankFusion/$scoreFusion can only be the first stage of an aggregation pipeline.";
    List.iter (fun (_, stages) -> List.iteri (fun i stage -> check_place ~first:0 i (Stage.of_spec stage)) stages) (pipelines spec)
  end

let names ~first stages =
  let named = List.map look stages in
  List.iteri (check_place ~first) named;
  named

let at_hand (host : Pipeline.host) docs =
  let docs = Seq.memoize docs in
  let rec all = { host with run = (fun ~vars name -> if name = "" then Pipeline.over all (Fun.const docs) ~vars else host.run ~vars name) } in
  (all, docs)

let rec is_in stages =
  let is_within stage = List.exists (function None, stages -> is_in stages | Some _, _ -> false) (Pipeline.inside stage) in
  List.exists (fun stage -> is_one stage || is_within stage) stages

let check_measured ~own ~is_measured stages =
  let rec check code own stages =
    if own && List.exists is_one stages then refuse code "$rankFusion and $scoreFusion are unsupported on timeseries collections";
    let within (name, stages) = check 10787901 (Option.fold ~none:false ~some:is_measured name) stages in
    List.iter within (List.concat_map Pipeline.inside stages)
  in
  check 10557301 own stages

(* ---- what its pipelines may be ----------------------------------------------------------------------------- *)

let selects = [ "$match"; "$sort"; "$limit"; "$skip"; "$sample"; "$geoNear"; "$score"; "$search"; "$vectorSearch" ]

let check_pipeline kind name stages =
  let code ranks scores = match kind with Ranks -> ranks | Scores -> scores in
  let has those = List.exists (fun (stage, _) -> List.mem stage those) stages in
  let begins those = has those && List.mem (fst (List.hd stages)) those in
  let by_text = match stages with ("$match", spec) :: _ -> Text_index.is_asked_in spec | _ -> false in
  let must =
    Printf.sprintf "All subpipelines to the %s stage must begin with one of $search, $vectorSearch, %s in the pipeline." name
      (match kind with Ranks -> "$geoNear, or have a custom $sort" | Scores -> "or have a custom $score")
  in
  if has [ "$rankFusion"; "$scoreFusion" ] then
    refuse (code 10473002 10473003) "%s input pipeline has a nested hybrid search stage ($rankFusion/$scoreFusion). %s" name must;
  if kind = Ranks && has [ "$score" ] then refuse 10614800 "$rankFusion input pipelines must not contain a $score stage.";
  if stages = [] then refuse (code 9834300 9402503) "%s input pipeline cannot be empty. %s" name must;
  if kind = Ranks && not (begins [ "$search"; "$vectorSearch"; "$geoNear" ] || has [ "$sort" ]) then
    refuse 9191100 "Pipeline did not begin with a ranked stage and did not contain an explicit $sort stage. %s" must;
  if kind = Scores && not (begins [ "$search"; "$vectorSearch" ] || by_text || has [ "$score" ]) then
    refuse 9402500 "%s Pipeline did not begin with a scored stage and did not contain an explicit $score stage." must;
  let selects_only (stage, (spec : Bson.t)) =
    let wrong why = refuse (code 9191103 9402502) "%s Only stages that retrieve, limit, or order documents are allowed." why in
    match (stage, spec) with
    | "$geoNear", Document near when List.mem_assoc "distanceField" near || List.mem_assoc "includeLocs" near ->
      wrong
        "$geoNear is only a selection stage if 'includeLocs' and 'distanceField' are not specified, because these options modify the input documents by adding \
         output fields."
    | "$geoNear", Document _ -> ()
    | "$geoNear", _ -> wrong ("Spec for $geoNear must be a BSON object, but was given: " ^ Message.value (Document [ (stage, spec) ]))
    | _ -> if not (List.mem stage selects) then wrong (stage ^ " is not a selection stage because it modifies or transforms the input documents.")
  in
  List.iter selects_only stages

(* ---- weights ------------------------------------------------------------------------------------------------- *)

(* How many characters have to come, go or change until one name is the other. *)
let distance a b =
  let row = Array.init (String.length b + 1) Fun.id in
  let line i c =
    Pace.step ();
    let across = ref row.(0) in
    row.(0) <- i + 1;
    let next j c' =
      let least = Int.min (if c = c' then !across else !across + 1) (1 + Int.min row.(j) row.(j + 1)) in
      across := row.(j + 1);
      row.(j + 1) <- least
    in
    String.iteri next b
  in
  String.iteri line a;
  row.(String.length b)

let weights name pipelines given =
  let own, others = List.partition (fun (pipeline, _) -> List.mem pipeline pipelines) given in
  let weight (pipeline, v) =
    match Bson.as_float v with
    | Some weight when weight >= 0. -> (pipeline, weight)
    | Some weight -> refuse 9460300 "%s's pipeline weight must be non-negative, but given %g for pipeline '%s'." name weight pipeline
    | None -> refuse 13118 "expected %s to have a numeric type, but it is a %s" pipeline (Schema.type_name v)
  in
  let own = List.map weight own and others = List.map fst others in
  let all = String.concat ", " in
  if List.compare_lengths given pipelines > 0 then
    refuse 9460301
      "%s input has more weights (%d) than pipelines (%d). If 'combination.weights' is specified, there must be a less or equal number of weights as pipelines, \
       each of which is unique and existing. Possible extraneous specified weights = [%s]" name (List.length given) (List.length pipelines) (all others);
  let meant other =
    let left = List.filter (fun pipeline -> not (List.mem_assoc pipeline own)) pipelines in
    let far = List.map (fun pipeline -> (distance other pipeline, pipeline)) left in
    let least = List.fold_left (fun least (far, _) -> Int.min least far) max_int far in
    Printf.sprintf "(provided: '%s' -> %s)" other
      (match List.filter (fun (far, _) -> far = least) far with
       | [ (_, one) ] -> "suggested: '" ^ one ^ "'"
       | several -> "suggestions: [" ^ all (List.map snd several) ^ "]")
  in
  if others <> [] then
    refuse 9967500
      "$%s stage contained (%d) weight(s) in 'combination.weights' that did not reference valid pipeline names. Suggestions for valid pipeline names: %s" name
      (List.length others) (all (List.map meant others));
  fun pipeline -> Option.value ~default:1. (List.assoc_opt pipeline own)

(* ---- one of its pipelines ----------------------------------------------------------------------------------------- *)

type part = {
  name : string;
  weight : float;
  stages : Pipeline.t;
  known : (string * Vars.known) list;
  gives : string list;  (** the scores that its own stages give *)
  reads : string list;  (** what of its documents is looked at *)
  raw : unit -> Bson.t -> Bson.t;  (** the rank or the score of one after the other *)
}

(* Equals share a place, and leave out as many behind it: 1, 1, 3. *)
let ranked (vars : Vars.t) known specs =
  let by spec = Some (Sorter.compile ~vars:{ vars with meta = known } spec) in
  let order =
    match List.find_opt (fun (stage, _) -> List.mem stage [ "$sort"; "$geoNear"; "$sample" ]) (List.rev specs) with
    | Some ("$sort", spec) -> by spec
    | Some ("$geoNear", _) -> by (Bson.doc [ ("far", Document [ ("$meta", String "geoNearDistance") ]) ])
    | _ -> None
  in
  let raw () =
    let count = ref 0 and rank = ref 0 and last = ref None in
    fun doc ->
      let key = Option.map (fun order -> (order, Sorter.key order doc)) order in
      let is_same = match (!last, key) with Some (_, before), Some (order, now) -> Sorter.compare_keys order before now = 0 | _ -> false in
      incr count;
      if not is_same then rank := !count;
      last := key;
      Bson.Int !rank
  in
  (Option.fold ~none:[] ~some:(fun order -> List.map fst (Sorter.fields order)) order, raw)

(* What each of these is worth, given all of them. *)
let worth kind normalization weight raws =
  match (kind, normalization) with
  | Ranks, _ -> fun rank -> 1. /. (60. +. rank) *. weight
  | Scores, "sigmoid" -> fun score -> Scoring.sigmoid score *. weight
  | Scores, "minMaxScaler" ->
    let weighed score = score *. weight in
    let scaled = Scoring.scaled (List.map weighed raws) in
    fun score -> scaled (weighed score)
  | Scores, _ -> fun score -> score *. weight

(* ---- all of them ------------------------------------------------------------------------------------------------------- *)

(* What a pipeline says of a document that it has found, and nothing is worse than zero. *)
type found = { raw : Bson.t; value : Bson.t; doc : Bson.t }
type entry = { bare : Bson.t; by : found option array }

let greater a b = if Bson.compare a b > 0 then a else b

let entry_of (vars : Vars.t) table entries ~many doc =
  let id = Bson.get doc "_id" in
  let key = Collation.value vars.collation (Option.value ~default:Bson.Null id) in
  match Fold.Table.find_opt table key with
  | Some entry -> entry
  | None ->
    let bare = Scored.bare doc in
    let bare = if id = None then Bson.Document (Bson.fields bare @ [ ("_id", Null) ]) else bare in
    let entry = { bare; by = Array.make many None } in
    Fold.Table.add table key entry;
    entries := entry :: !entries;
    entry

(* The documents of one, and what they are worth as soon as all of them are there. *)
let gathering entry_of kind normalization at (part : part) =
  let raw = part.raw () and docs = ref [] in
  let add doc = let raw = raw doc in docs := (doc, raw, Scoring.number raw) :: !docs in
  let close () =
    let docs = List.rev !docs in
    let worth = worth kind normalization part.weight (List.map (fun (_, _, score) -> score) docs) in
    let one (doc, raw, score) =
      let entry = entry_of doc in
      let before = Option.value ~default:{ raw = Int 0; value = Int 0; doc } entry.by.(at) in
      entry.by.(at) <- Some { raw = greater raw before.raw; value = greater (Float (worth score)) before.value; doc }
    in
    List.iter one docs
  in
  (add, close)

let details kind normalization expression parts =
  let how =
    match expression with
    | Some e -> [ ("method", Bson.String "custom expression"); ("expression", String (Scoring.written e)) ]
    | None -> [ ("method", String "average") ]
  in
  let about =
    match kind with
    | Ranks ->
      [ ( "description",
          Bson.String
            "value output by reciprocal rank fusion algorithm, computed as sum of (weight * (1 / (60 + rank))) across input pipelines from which this document is \
             output, from:" ) ]
    | Scores ->
      [ ( "description",
          Bson.String
            "the value calculated by combining the scores (either normalized or raw) across input pipelines from which this document is output from:" );
        ("normalization", String normalization); ("combination", Document how) ]
  in
  let of_part part found =
    let given name found = if List.mem name part.gives then Some (Scored.find name found.doc) else None in
    let weight = ("weight", Bson.Float part.weight) in
    let said =
      match (kind, found) with
      | Ranks, None -> [ ("rank", Bson.String "NA") ]
      | Ranks, Some found ->
        [ ("rank", found.raw); weight ] @ Option.to_list (Option.map (fun score -> ("value", score)) (given "score" found)) @ [ ("details", Array []) ]
      | Scores, None -> [ ("inputPipelineRawScore", Bson.Int 0); weight; ("value", Int 0) ]
      | Scores, Some found ->
        let details = Option.value ~default:(Bson.Array []) (given "scoreDetails" found) in
        [ ("inputPipelineRawScore", found.raw); weight; ("value", found.value); ("details", details) ]
    in
    Bson.Document (("inputPipelineName", Bson.String part.name) :: said)
  in
  fun score entry -> Bson.Document ((("value", score) :: about) @ [ ("details", Array (List.map2 of_part parts (Array.to_list entry.by))) ])

let numbered parts = List.mapi (fun i part -> (part, Bson.String ("$" ^ string_of_int i))) parts

(* One score of those that the pipelines give. *)
let combined kind (vars : Vars.t) expression parts =
  match expression with
  | None ->
    let e = Expr.compile (Bson.doc [ ((match kind with Ranks -> "$add" | Scores -> "$avg"), Array (List.map snd (numbered parts))) ]) in
    fun _ values -> Expr.run e values
  | Some e ->
    let { Options.named; bind } = Options.lets ~vars (Document (List.map (fun (part, place) -> (part.name, place)) (numbered parts))) in
    let e = Expr.compile ~vars:(Vars.and_ named vars) e in
    fun doc values -> bind values; Expr.run e doc

let stages context name spec : Pipeline.t =
  let kind = Option.get (kind name) and pipelines = pipelines spec in
  let input = Declared.object_ spec "input" and combination = Declared.object_ spec "combination" and is_detailed = Declared.flag spec "scoreDetails" in
  let normalization = Option.value ~default:"none" (Declared.text input "normalization") in
  let names = List.sort String.compare (List.map fst pipelines) in
  let asked : Bson.t = if kind = Scores || is_detailed then Document [ ("$meta", String "score") ] else Null in
  let read (pipeline, stages) =
    let specs = List.map Stage.of_spec stages in
    check_pipeline kind name specs;
    let stages, known = context.compile ~first:(pipeline = List.hd names) ~asked stages in
    Path.check_name ~alone:true ~of_:(name ^ " pipeline names must follow the naming rules of field path expressions.") pipeline;
    let reads, raw = match kind with Ranks -> ranked context.vars known specs | Scores -> ([], fun () -> Scored.find "score") in
    let gives = List.concat_map (Scored.given ~wanted:Scored.names ~later:[ ("$group", asked) ]) specs in
    { name = pipeline; weight = 1.; stages; known; gives; reads; raw }
  in
  let read = List.map read pipelines in
  let way = Declared.text combination "method" and given = Bson.get combination "expression" in
  let expression = if way = Some "expression" then given else None in
  if way <> None && (way = Some "expression") <> (given <> None) then
    refuse 10017300 "combination.expression should only be specified when combination.method has the value \"expression\"";
  if expression <> None && Declared.there combination "weights" then
    refuse 10017301 "both combination.expression and combination.weights cannot be specified";
  let weight = weights name names (Bson.fields (Declared.object_ combination "weights")) in
  let parts = List.map (fun name -> let part = List.find (fun part -> part.name = name) read in { part with weight = weight name }) names in
  let first = List.hd parts in
  List.iter (fun part -> Nearby.check_place ~behind:false part.stages) (List.tl parts);
  let combined =
    (* what the first one knew of a document is lost, and what the others did is nobody's mistake but who asks *)
    let lost = List.filter_map (fun (name, _) -> if name = "score" || name = "scoreDetails" then None else Some (name, Vars.Lost)) first.known in
    combined kind { context.vars with meta = lost } expression parts
  in
  let details = if is_detailed then Some (details kind normalization expression parts) else None in
  let paths = match expression with None -> Some [ "_id" ] | Some e -> Option.map (List.cons "_id") (Expr.paths e) in
  let scored entry =
    let value i found = (string_of_int i, Option.fold ~none:(Bson.Int 0) ~some:(fun found -> found.value) found) in
    let values = Bson.Document (List.mapi value (Array.to_list entry.by)) in
    let score = Bson.Float (Scoring.number (combined entry.bare values)) in
    Scored.set (("score", score) :: Option.to_list (Option.map (fun details -> ("scoreDetails", details score entry)) details)) entry.bare
  in
  let flow ~asked (host : Pipeline.host) =
    Flow.gather (fun () ->
        let entries = ref [] in
        let entry_of = entry_of context.vars (Fold.Table.create 64) entries ~many:(List.length parts) in
        let gathering = gathering entry_of kind normalization in
        let run i part =
          let add, close = gathering (i + 1) part in
          let asked = match (asked, paths) with Some asked, Some paths -> Some (paths @ part.reads @ asked) | _ -> None in
          host.run ~vars:{ context.vars with fixed = true } context.from ?asked [] part.stages { push = (fun doc -> add doc; true); finish = ignore };
          close ()
        in
        let add, close = gathering 0 first in
        let result () =
          close ();
          List.iteri run (List.tl parts);
          Seq.map scored (List.to_seq (List.rev !entries))
        in
        { add; result })
  in
  (* where all read the same that is at hand, that has to be there for all of them *)
  let reads = if context.from = "" && List.tl parts <> [] then None else Option.map (List.append first.reads) paths in
  let best_first = Bson.doc [ ("score", Document [ ("$meta", String "score") ]); ("_id", Int 1) ] in
  let by, sorted = Stage.sort ~vars:{ context.vars with meta = [ ("score", There) ] } best_first in
  let stage name spec kind reads flow : Pipeline.stage = { name; spec; kind; reads; fate = Fun.const Projection.Stays; flow } in
  first.stages @ [ stage name spec (Union { flow; meeting = None }) reads (flow ~asked:None); stage "$sort" best_first (Sort sorted) (Some by) (Fun.const (sorted None)) ]
