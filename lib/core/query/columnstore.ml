let name = "columnstore"
let is_one = List.exists (fun (_, v) -> v = Bson.String name)

let refuse format = Refused.refuse 67 format

(* the number of a field has two bytes in the file, and nobody makes good use of so many *)
let most = 1000

let check keys options =
  let v = List.assoc_opt Wildcard.projection options in
  Option.iter Wildcard.check_projection v;
  let named = Option.fold ~none:[] ~some:Wildcard.chosen v in
  if List.map fst keys <> [ "$**" ] || named = [] || not (List.for_all snd named) then
    refuse "An index of columns has the key { $**: \"%s\" } and a '%s' that names its fields, such as { town: 1, stars: 1 }" name Wildcard.projection;
  if List.compare_length_with named most > 0 then refuse "An index of columns can have %d fields" most;
  [ (Wildcard.projection, Option.get v) ]

let paths options =
  let named = List.concat_map (fun (_, v) -> Wildcard.chosen v) options in
  Array.of_list (List.map (fun (names, _) -> Path.of_names names) (List.sort_uniq compare named))
