(* Pipelines, over a collection and over plain objects. [named] gives what they look up elsewhere. *)

(* A pipeline can write to every collection that it can read. *)
let of_collection c stages ~named =
  let seen = ref [ c ] in
  let others name =
    let c = named name in
    if not (List.memq c !seen) then seen := c :: !seen;
    Lists.data c
  in
  let docs = match Minimongo.aggregate ~others (Lists.data c) stages with docs -> Ok docs | exception e -> Error e in
  List.iter Lists.let_know !seen;
  match docs with Ok docs -> docs | Error e -> raise e

let of_objects objects stages ~named =
  let read ?only:_ name =
    let all = lazy (named name) in
    fun selector -> List.to_seq (List.filter Query.Matcher.(matches (compile selector)) (Lazy.force all))
  in
  let pipeline = Query.Aggregate.compile stages in
  Query.Aggregate.run ~read pipeline (Seq.map (Value.ordered_part (Query.Aggregate.fields pipeline)) (List.to_seq objects))
