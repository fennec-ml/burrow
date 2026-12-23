let field = "\000textScore"
let none = Fold.missing

let put score (doc : Bson.t) =
  match (score, doc) with Some score, Document fields -> Bson.Document ((field, Bson.Float score) :: fields) | _ -> doc
let find : Bson.t -> Bson.t = function Document ((name, score) :: _) when name == field -> score | _ -> none
let bare : Bson.t -> Bson.t = function Document ((name, _) :: fields) when name == field -> Document fields | v -> v

let carry (from : Bson.t) (into : Bson.t) =
  match (from, into) with
  | Document (((name, _) as score) :: _), Document fields when name == field && find into == none -> Bson.Document (score :: fields)
  | _ -> into

(* what is called by the second name is the score of whatever has found the documents *)
let is_name name = name = "textScore" || name = "score"
let refuse name = Refused.refuse 40218 "query requires %s metadata, but it is not available" (if name = "textScore" then "text score" else name)

let rec is_asked (v : Bson.t) =
  match v with
  | Document [ ("$meta", String name) ] -> is_name name
  | Document fields -> List.exists (fun (_, v) -> is_asked v) fields
  | Array l -> List.exists is_asked l
  | _ -> false

type vars = (string * Bson.t ref) list

let unknown vars = List.filter (fun (name, _) -> name != field) vars
let known vars = (field, ref Bson.Null) :: unknown vars
let is_known vars = List.exists (fun (name, _) -> name == field) vars
