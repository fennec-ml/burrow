type 'i t = { index : 'i; search : Text_index.search; met : (string * Bson.t) list; prefix : string; beside : Matcher.t }

let refuse () =
  Refused.refuse 291
    "failed to use text index to satisfy $text query (if text index is compound, are equality predicates given for all prefix fields?)"

(* the condition that says which value a field has, and that *)
let value nodes (field : Key.field) =
  let is_said (node : Selector.node) =
    match node with
    | Field (name, (Eq v | In ([| v |], []))) when String.equal name field.name -> Some (node, (name, v))
    | _ -> None
  in
  match List.find_map is_said nodes with Some said -> said | None -> refuse ()

let index_of spec_of indexes =
  let texts i = Option.map (fun texts -> (i, texts)) (spec_of i : Key.spec).text in
  match List.find_map texts indexes with None -> Refused.refuse 27 "text index required for $text query" | Some found -> found

let choose spec_of indexes selector ({ asked; beside; around } : Matcher.text) =
  let index, texts = index_of spec_of indexes in
  let spec = spec_of index and search = texts.search asked and around = Option.value ~default:[] around in
  if spec.hidden then Refused.refuse 291 "need exactly one text index for $text query";
  let said, met = List.split (List.map (value beside) (List.filteri (fun at _ -> at < texts.before) spec.fields)) in
  let facts, _ = Facts.of_nodes (List.concat_map Facts.conjuncts (beside @ around)) in
  let is_left_out = function _, Bson.Null -> spec.sparse | _ -> false in
  let has_all = match spec.partial with Some (_, filter) -> Facts.implied facts (Matcher.node filter) | None -> true in
  if List.exists is_left_out met || not has_all then refuse ();
  let prefix, is_whole = Text_index.prefix (List.map snd met) in
  let is_left node = not (is_whole && List.memq node said) in
  { index; search; met; prefix; beside = Matcher.of_nodes (Matcher.source selector) (List.filter is_left beside @ around) }
