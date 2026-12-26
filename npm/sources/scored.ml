(* Nothing lies beside a document in this package, which has neither texts nor the stages that give scores. So nobody can ask for it. *)

let field = "\000beside"
let none = Fold.missing
let set _ doc = doc
let put _ doc = doc
let find _ _ = none
let bare doc = doc
let carry _ into = into
let asked _ = []
let asks _ = false
let is_asked _ = false
let names = []
let text = []

let lost =
  List.map
    (fun name -> (name, Vars.Lost))
    [ "textScore"; "score"; "scoreDetails"; "geoNearDistance"; "geoNearPoint"; "searchScore"; "vectorSearchScore"; "searchRootDocumentId"; "recordId";
      "sortKey" ]

let of_records = []
let of_collection _ = []
let are_there _ = []
let opened _ = []
let among _ _ = []
let of_find _ ~is_near:_ ~sort:_ _ = []
let by _ _ = None
let placed _ ~distance:_ ~place:_ doc = doc
let told_by _ ~nearest:_ _ _ = None
let told_score _ doc = doc
let told _ doc = doc
let all_told _ docs = docs
let by_chance _ sample = sample

let refuse name =
  let code = if name = "sortKey" then 2 else if List.mem_assoc name lost then 40218 else if name = "stream" then 9692105 else 17308 in
  Refused.refuse code "query requires %s metadata, but it is not available" name

let missing_at_times =
  [ "searchScoreDetails"; "searchHighlights"; "searchSequenceToken"; "indexKey"; "randVal"; "timeseriesBucketMinTime"; "timeseriesBucketMaxTime" ]

let reader _ name = if List.mem name missing_at_times then None else refuse name
let check _ _ = ()
let is_beside _ = false

type stage = string * Bson.t

let first_pipeline _ = []
let along ~wanted:_ ~in_facet:_ ~later:_ known stages = (List.map (Fun.const (known, [])) stages, known)
let given ~wanted:_ ~later:_ _ = []
let needed _ = []
let for_both _ = []
