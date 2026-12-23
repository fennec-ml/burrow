let images = "changeStreamPreAndPostImages"
let has_images d = Option.bind (Bson.get d images) (fun d -> Bson.get_bool d "enabled") = Some true

let all ?(temporary = false) (kind : Kind.t) ~images:kept rule =
  let limits, others = match kind with Capped _ -> (Kind.options kind, []) | Ordinary | View _ | Clustered _ | Series _ -> ([], Kind.options kind) in
  let temporary = if temporary then [ ("temp", Bson.Bool true) ] else [] in
  let kept = if kept then [ (images, Bson.doc [ ("enabled", Bson.Bool true) ]) ] else [] in
  let rule = Option.fold ~none:[] ~some:(fun rule -> Bson.fields (Validation.options rule)) rule in
  Bson.Document (limits @ temporary @ kept @ rule @ others)
