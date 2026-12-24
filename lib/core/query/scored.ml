open Refused
open Vars

(* ---- in a document ---------------------------------------------------------------------------------- *)

let field = "\000beside"
let none = Fold.missing
let all : Bson.t -> (string * Bson.t) list = function Document ((name, Document known) :: _) when name == field -> known | _ -> []
let bare : Bson.t -> Bson.t = function Document ((name, _) :: fields) when name == field -> Document fields | v -> v
let find name doc = Option.value ~default:none (List.assoc_opt name (all doc))

let set known doc =
  match (known, bare doc) with _ :: _, Document fields -> Bson.Document ((field, Document (known @ all doc)) :: fields) | _ -> doc

let put score doc = match score with Some score -> set [ ("textScore", Bson.Float score); ("score", Float score) ] doc | None -> doc
let carry from into = if List.is_empty (all into) then set (all from) into else into

(* ---- what is asked -------------------------------------------------------------------------------------- *)

let of_texts = [ "textScore"; "score" ]
let of_scores = [ "score"; "scoreDetails" ]
let of_places = [ "geoNearDistance"; "geoNearPoint" ]
let names = "textScore" :: (of_scores @ of_places)
let text = List.map (fun name -> (name, There)) of_texts
let lost = List.map (fun name -> (name, Lost)) (names @ [ "searchScore"; "vectorSearchScore"; "searchRootDocumentId"; "recordId"; "sortKey" ])

(* These need the scores themselves, whoever else asks for them. *)
let is_scoring name = List.mem name [ "$score"; "$rankFusion"; "$scoreFusion" ]

let rec asked : Bson.t -> string list = function
  | Document [ ("$meta", String name) ] -> [ name ]
  | Document fields -> List.concat_map (fun (name, v) -> if is_scoring name then names else asked v) fields
  | Array l -> List.concat_map asked l
  | _ -> []

let is_asked v = let asked = asked v in List.exists (fun name -> List.mem name asked) of_texts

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
let makes_others name = List.mem name [ "$group"; "$sortByCount"; "$count"; "$bucket"; "$bucketAuto"; "$facet"; "$rankFusion"; "$scoreFusion" ]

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

let given ~wanted ~later ((name, spec) : stage) =
  let given =
    match name with
    | "$match" when Text_index.is_asked_in spec -> if List.exists (fun name -> List.mem name of_texts) (needed later) then of_texts else []
    | "$geoNear" -> "geoNearDistance" :: List.filter (( = ) "geoNearPoint") (needed later)
    | "$score" | "$rankFusion" | "$scoreFusion" -> "score" :: (if has_details spec then [ "scoreDetails" ] else [])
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
let is_beside = List.exists (fun (_, state) -> state <> Lost)

let rec behind ~wanted ~in_facet ~later known (((name, spec) as stage) : stage) =
  let given = given ~wanted ~later stage in
  let without names = List.filter (fun (name, _) -> not (List.mem name names)) in
  let now known = List.map (fun name -> (name, There)) given @ without given known in
  let gone names = List.filter_map (fun name -> if List.mem name wanted then Some (name, Lost) else None) names in
  let lose known = List.map (fun (name, _) -> (name, Lost)) (if in_facet then known else without of_scores known) in
  match name with
  | "$match" when Text_index.is_asked_in spec -> now (gone of_texts)
  | "$geoNear" -> now (gone of_places)
  | "$score" -> now (if is_scaled spec then opened known else known)
  | "$rankFusion" | "$scoreFusion" -> now (lose (snd (along ~wanted ~in_facet ~later:[] known (stages (first_pipeline spec)))))
  | "$unionWith" ->
    let _, others = along ~wanted ~in_facet:false ~later:(for_both later) [] (stages (list (Bson.get spec "pipeline"))) in
    let of_both state = function None | Some Before -> Before | Some There when state = Lost -> There | Some _ -> state in
    List.map (fun (name, state) -> (name, of_both state (List.assoc_opt name others))) known
  | _ -> if makes_others name then lose known else known

and along ~wanted ~in_facet ~later known stages =
  let rec go n known = function
    | stage :: later when n > 0 ->
      let known = if for_both [ stage ] = [] then opened known else known in
      let places, last = go (n - 1) (if wanted = [] then known else behind ~wanted ~in_facet ~later known stage) later in
      ((known, later) :: places, last)
    | _ -> ([], known)
  in
  go (List.length stages) known (stages @ later)
