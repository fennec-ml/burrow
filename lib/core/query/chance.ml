(* Who draws twice finds fewer. *)
let rec steady (selector : Bson.t) : Bson.t =
  let part : string * Bson.t -> (string * Bson.t) option = function
    | "$and", Array l -> Some ("$and", Array (List.map steady l))
    | "$expr", Document [ ("$and", Array l) ] -> Some ("$expr", Document [ ("$and", Array (List.filter Options.is_steady l)) ])
    | field -> if Options.is_steady (Document [ field ]) then Some field else None
  in
  Document (List.filter_map part (Bson.fields selector))

let once_more matcher =
  let selector = Matcher.source matcher in
  if Options.is_steady selector then matcher else Matcher.compile ~vars:(Matcher.compiled_with matcher) (steady selector)
