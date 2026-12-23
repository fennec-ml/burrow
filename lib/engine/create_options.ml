let images = "changeStreamPreAndPostImages"
let has_images d = Option.bind (Bson.get d images) (fun d -> Bson.get_bool d "enabled") = Some true
let collation d = Option.bind (Bson.get d "collation") Query.Collation.of_bson

let all ?(temporary = false) ?collation (kind : Kind.t) ~images:kept rule =
  let first, last = match kind with Capped _ | View _ -> (Kind.options kind, []) | Ordinary | Clustered _ | Series _ -> ([], Kind.options kind) in
  let temporary = if temporary then [ ("temp", Bson.Bool true) ] else [] in
  let kept = if kept then [ (images, Bson.doc [ ("enabled", Bson.Bool true) ]) ] else [] in
  let rule = Option.fold ~none:[] ~some:(fun rule -> Bson.fields (Validation.options rule)) rule in
  let collation = Option.fold ~none:[] ~some:(fun c -> [ ("collation", Query.Collation.to_bson c) ]) collation in
  Bson.Document (first @ temporary @ kept @ rule @ collation @ last)
