module Values = Map.Make (Bson)

let path = Path.parse ~digits:true

let values ?collation path docs =
  let one found doc =
    let found = ref found in
    let add v = let seen = Collation.value collation v in if not (Values.mem seen !found) then found := Values.add seen v !found in
    Path.keys path doc (function Some v when v != Path.empty -> add v | _ -> ());
    !found
  in
  List.map snd (Values.bindings (Seq.fold_left one Values.empty docs))
