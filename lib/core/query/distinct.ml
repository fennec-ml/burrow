module Values = Set.Make (Bson)

let path = Path.parse ~digits:true

let values path docs =
  let one found doc =
    let found = ref found in
    Path.keys path doc (function Some v when v != Path.empty -> found := Values.add v !found | _ -> ());
    !found
  in
  Values.elements (Seq.fold_left one Values.empty docs)
