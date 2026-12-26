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
  let host = Query.Aggregate.among (fun name -> List.to_seq (named name)) and pipeline = Query.Aggregate.compile stages in
  if Query.Aggregate.output pipeline <> None then Refused.refuse 72 "$out and $merge write into a collection, and here is none";
  Query.Aggregate.run ~host pipeline (Seq.map (Value.part ~in_order:true (Query.Aggregate.paths pipeline)) (List.to_seq objects))
