(* Nothing lies beside a document in this package, which has neither texts nor the stages that give scores. So nobody can ask for it. *)

let field = "\000beside"
let none = Fold.missing
let set _ doc = doc
let put _ doc = doc
let find _ _ = none
let bare doc = doc
let carry _ into = into
let asked _ = []
let is_asked _ = false
let names = []
let text = []

let lost =
  List.map
    (fun name -> (name, Vars.Lost))
    [ "textScore"; "score"; "scoreDetails"; "geoNearDistance"; "geoNearPoint"; "searchScore"; "vectorSearchScore"; "searchRootDocumentId"; "recordId";
      "sortKey" ]

let refuse name =
  let code = if name = "sortKey" then 2 else if List.mem_assoc name lost then 40218 else if name = "stream" then 9692105 else 17308 in
  Refused.refuse code "query requires %s metadata, but it is not available" name

let check _ _ = ()
let is_beside _ = false

type stage = string * Bson.t

let first_pipeline _ = []
let along ~wanted:_ ~in_facet:_ ~later:_ known stages = (List.map (Fun.const (known, [])) stages, known)
let given ~wanted:_ ~later:_ _ = []
let needed _ = []
let for_both _ = []
