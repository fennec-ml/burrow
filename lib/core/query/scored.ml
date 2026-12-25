open Refused
open Vars

(* ---- in a document ---------------------------------------------------------------------------------- *)

let field = "\000beside"
let none = Fold.missing
let all : Bson.t -> (string * Bson.t) list = function Document ((name, Document known) :: _) when name == field -> known | _ -> []
let bare : Bson.t -> Bson.t = function Document ((name, _) :: fields) when name == field -> Document fields | v -> v

(* a document that nothing has sorted has none of the values that it would be sorted by *)
let find name doc = match List.assoc_opt name (all doc) with Some known -> known | None -> if name = "sortKey" then Array [] else none

let set known doc =
  match (known, bare doc) with _ :: _, Document fields -> Bson.Document ((field, Document (known @ all doc)) :: fields) | _ -> doc

let put score doc = match score with Some score -> set [ ("textScore", Bson.Float score); ("score", Float score) ] doc | None -> doc
let told tell doc = match tell with Some tell -> tell doc | None -> doc
let all_told tell docs = if Option.is_none tell then docs else Seq.map (fun (at, doc) -> (at, told tell doc)) docs
let told_score score doc = if List.mem_assoc "textScore" (all doc) then doc else put (score doc) doc
let carry from into = match all from with _ :: _ as known when List.is_empty (all into) -> set known into | _ -> into

(* ---- what is asked -------------------------------------------------------------------------------------- *)

let of_texts = [ "textScore"; "score" ]
let of_scores = [ "score"; "scoreDetails" ]
let of_places = [ "geoNearDistance"; "geoNearPoint" ]
let names = "textScore" :: (of_scores @ of_places)
let text = List.map (fun name -> (name, There)) of_texts
let of_records = [ ("recordId", There); ("sortKey", Before) ]
let lost = List.map (fun name -> (name, Lost)) (names @ [ "searchScore"; "vectorSearchScore"; "searchRootDocumentId" ] @ List.map fst of_records)

(* These need the scores themselves, whoever else asks for them. *)
let is_scoring = function "$score" | "$rankFusion" | "$scoreFusion" -> true | _ -> false

(* Each query wants to know it, and most often there is nothing. *)
let rec asks : Bson.t -> bool = function Document fields -> has_one fields | Array l -> List.exists asks l | _ -> false

and has_one = function
  | (("$meta" | "$score" | "$rankFusion" | "$scoreFusion"), _) :: _ -> true
  | (_, ((Document _ | Array _) as v)) :: rest -> asks v || has_one rest
  | _ :: rest -> has_one rest
  | [] -> false

let rec all_asked : Bson.t -> string list = function
  | Document [ ("$meta", String name) ] -> [ name ]
  | Document fields -> List.concat_map (fun (name, v) -> if is_scoring name then names else all_asked v) fields
  | Array l -> List.concat_map all_asked l
  | _ -> []

let asked v = if asks v then all_asked v else []
let is_asked v = asks v && let asked = all_asked v in List.exists (fun name -> List.mem name asked) of_texts
let among asked = List.filter (fun (name, _) -> List.mem name asked)
let is_of_records (name, _) = List.mem_assoc name of_records
let of_collection = List.filter is_of_records

(* If it is lost, or where there was no $sample, it is the same for all. *)
let by known : Bson.t -> string option = function
  | Document [ ("$meta", String (("textScore" | "score" | "geoNearDistance" | "randVal") as name)) ] when name = "randVal" || List.mem_assoc name known ->
    Some (match List.assoc_opt name known with Some (There | Before) -> name | Some Lost | None -> "")
  | _ -> None

(* Whoever has the documents is asked for these. *)
let are_there known = List.filter_map (function _, Lost -> None | name, (There | Before) -> Some name) known

let refuse name =
  let what =
    match name with
    | "textScore" -> "text score"
    | "searchScore" -> "$search score"
    | "vectorSearchScore" -> "$vectorSearch score"
    | "searchRootDocumentId" -> "$search root document id"
    | "geoNearDistance" -> "$geoNear distance"
    | "geoNearPoint" -> "$geoNear point"
    | "sortKey" -> refuse 2 "cannot use sortKey $meta projection without a sort"
    | _ when List.mem_assoc name lost -> name
    | _ -> refuse (if name = "stream" then 9692105 else 17308) "Unsupported $meta field: %s" name
  in
  refuse 40218 "query requires %s metadata, but it is not available" what

let missing_at_times =
  [ "searchScoreDetails"; "searchHighlights"; "searchSequenceToken"; "indexKey"; "randVal"; "timeseriesBucketMinTime"; "timeseriesBucketMaxTime" ]

let reader known name =
  match List.assoc_opt name known with
  | Some There -> Some (find name)
  | Some Lost -> None
  | Some Before | None ->
    if name = "changeStreamControlEvent" then Some (Fun.const (Bson.Bool false)) else if List.mem name missing_at_times then None else refuse name

let check known asked = Option.iter refuse (List.find_opt (fun name -> List.mem name names && not (List.mem_assoc name known)) asked)

(* ---- on the way through a pipeline ------------------------------------------------------------------------------ *)

type stage = string * Bson.t

let list (v : Bson.t option) : Bson.t list = match v with Some (Array l) -> l | _ -> []
let stages l : stage list = List.concat_map Bson.fields l

let first_pipeline spec =
  let pipelines = Option.bind (Bson.get spec "input") (fun input -> Bson.get input "pipelines") in
  let first = List.sort (fun (a, _) (b, _) -> String.compare a b) (Option.fold ~none:[] ~some:Bson.fields pipelines) in
  match first with (_, stages) :: _ -> list (Some stages) | [] -> []

let has_details spec = Bson.get spec "scoreDetails" = Some (Bool true)
let is_scaled spec = Bson.get spec "normalization" = Some (String "minMaxScaler")
let makes_others = function "$group" | "$sortByCount" | "$count" | "$bucket" | "$bucketAuto" | "$facet" | "$rankFusion" | "$scoreFusion" -> true | _ -> false

(* Nobody asks anything of these documents behind a stage that makes others of them. A $redact wants all of a document, and MongoDB forgets that this is not
   all that a stage can ask for: neither what it asks itself counts, nor what comes behind it. *)
let rec needed : stage list -> string list = function
  | [] -> []
  | (name, spec) :: rest ->
    let part option = Option.fold ~none:[] ~some:asked (Bson.get spec option) in
    let own =
      match name with
      | "$score" -> "score" :: part "score"
      | "$rankFusion" | "$scoreFusion" ->
        let first = stages (first_pipeline spec) in
        needed first @ (if has_details spec && List.exists (fun (_, spec) -> has_details spec) first then [ "scoreDetails" ] else [])
      | "$facet" -> List.concat_map (fun (_, pipeline) -> needed (stages (list (Some pipeline)))) (Bson.fields spec)
      | "$unionWith" | "$redact" -> []
      | "$lookup" -> part "let"
      | "$graphLookup" -> part "startWith"
      | _ -> asked spec
    in
    if makes_others name || name = "$redact" then own else own @ needed rest

let placed wanted ~distance ~place doc =
  set (among wanted [ ("geoNearDistance", Bson.Float distance); ("geoNearPoint", place); ("sortKey", Array [ Float distance ]) ]) doc

let told_by known ~nearest centre field =
  let path = Path.parse field in
  let tell wanted doc =
    if List.exists (fun name -> List.mem_assoc name (all doc)) wanted then doc
    else let distance, place = nearest centre path doc in placed wanted ~distance ~place doc
  in
  match among of_places (List.map (fun (name, _) -> (name, name)) known) with [] -> None | l -> Some (tell (List.map fst l))

let by_chance given (sample : Flow.stage) : Flow.stage =
  let told doc = set [ ("randVal", Bson.Float (Id.random ())) ] doc in
  if given = [] then sample else fun out -> sample (Flow.map told out)

let given ~wanted ~later ((name, spec) : stage) =
  let given =
    match name with
    | "$match" when Text_index.is_asked_in spec -> if List.exists (fun name -> List.mem name of_texts) (needed later) then of_texts else []
    | "$geoNear" -> "geoNearDistance" :: "sortKey" :: List.filter (( = ) "geoNearPoint") (needed later)
    | "$score" | "$rankFusion" | "$scoreFusion" -> "score" :: (if has_details spec then [ "scoreDetails" ] else [])
    | "$sample" -> [ "randVal" ]
    | _ -> []
  in
  List.filter (fun name -> List.mem name wanted) given

(* These MongoDB has done by the pipeline of a $unionWith right before them, too. *)
let rec for_both : stage list -> stage list = function
  | (("$match" | "$project" | "$set" | "$addFields" | "$unset" | "$replaceRoot" | "$replaceWith" | "$unionWith"), _) as stage :: rest -> stage :: for_both rest
  | (("$score", spec) as stage) :: rest -> stage :: (if is_scaled spec then [] else for_both rest)
  | (("$fill", spec) as stage) :: rest when Bson.get spec "sortBy" = None -> stage :: for_both rest
  | (("$skip", n) as stage) :: rest when Bson.as_float n = Some 0. -> stage :: for_both rest
  | _ -> []

let opened = List.map (function name, Before -> (name, There) | known -> known)

let of_find known ~is_near ~sort fields =
  let has_order = match sort with Bson.Document (_ :: _ as sort) -> not (List.mem_assoc "$natural" sort) | _ -> false in
  let near = if is_near then among (asked fields @ asked sort) (List.map (fun name -> (name, There)) of_places) else [] in
  let known = among (if known = [] then [] else asked fields) (if has_order then opened known else known) in
  near @ List.filter (fun (name, state) -> state <> Lost || not (List.mem name (asked sort))) known

(* It is a mistake to ask what the documents of a collection are sorted by if nothing sorts them, but only for a $project that comes first. *)
let sorted ~first name known = if List.mem name first then known else List.map (function "sortKey", Before -> ("sortKey", There) | known -> known) known
let is_beside = List.exists (fun (_, state) -> state <> Lost)

let rec behind ~wanted ~in_facet ~later known (((name, spec) as stage) : stage) =
  let given = given ~wanted ~later stage in
  let without names = List.filter (fun (name, _) -> not (List.mem name names)) in
  let now known = List.map (fun name -> (name, There)) given @ without given known in
  let gone names = List.filter_map (fun name -> if List.mem name wanted then Some (name, Lost) else None) names in
  let found names = now (gone names @ of_collection known) in
  let lose known = List.map (fun (name, _) -> (name, Lost)) (if in_facet then known else without of_scores known) in
  match name with
  | "$match" when Text_index.is_asked_in spec -> found of_texts
  | "$geoNear" -> found of_places
  | "$sample" -> now known
  | "$redact" -> List.map (fun known -> if is_of_records known then (fst known, Lost) else known) known
  | "$score" -> now (if is_scaled spec then opened known else known)
  | "$rankFusion" | "$scoreFusion" -> now (lose (snd (along ~wanted ~in_facet ~later:[] known (stages (first_pipeline spec)))))
  | "$unionWith" ->
    let _, others = along ~wanted ~in_facet:false ~later:(for_both later) (among wanted of_records) (stages (list (Bson.get spec "pipeline"))) in
    let of_both state = function None | Some Before -> Before | Some There when state = Lost -> There | Some _ -> state in
    List.map (fun (name, state) -> (name, of_both state (List.assoc_opt name others))) known
  | _ -> if makes_others name then lose known else known

and along ~wanted ~in_facet ~later known stages =
  let rec go n known = function
    | stage :: later when n > 0 ->
      let known = sorted ~first:[ "$match"; "$unionWith"; "$project" ] (fst stage) (if for_both [ stage ] = [] then opened known else known) in
      let next () = sorted ~first:[ "$match"; "$unionWith" ] (fst stage) (behind ~wanted ~in_facet ~later known stage) in
      let places, last = go (n - 1) (if wanted = [] then known else next ()) later in
      ((known, later) :: places, last)
    | _ -> ([], known)
  in
  go (List.length stages) known (stages @ later)
