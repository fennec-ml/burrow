let images = "changeStreamPreAndPostImages"
let has_images d = Option.bind (Bson.get d images) (fun d -> Bson.get_bool d "enabled") = Some true

let all ?(temporary = false) (kind : Kind.t) ~images:kept rule =
  let own = Kind.options kind and rule = Option.fold ~none:[] ~some:(fun rule -> Bson.fields (Validation.options rule)) rule in
  let kept = if kept then [ (images, Bson.doc [ ("enabled", Bson.Bool true) ]) ] else [] in
  let kept = if temporary then ("temp", Bson.Bool true) :: kept else kept in
  Bson.Document (match kind with Capped _ -> own @ kept @ rule | Ordinary | View _ | Clustered _ | Series _ -> kept @ rule @ own)
