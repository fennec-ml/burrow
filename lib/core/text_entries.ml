open Query

type t = { text : Text_index.t; memory : Text_index.memory }

let none (spec : Key.spec) = Option.map (fun (text : Text_index.t) -> { text; memory = text.memory }) spec.text
let id = string_of_int
let write t ~gone ~come = { t with memory = t.memory.edited (fun table -> t.text.write table ~gone ~come) }

let moved spec t ~at ~before ~after =
  match Key.text_change spec t.text ~id:(id at) ?before ?after () with
  | None -> t
  | Some now -> write t ~gone:[ id at ] ~come:(Option.to_list now)

let enter spec t docs = write t ~gone:[] ~come:(List.of_seq (Seq.filter_map (fun (at, doc) -> Key.text_document spec t.text ~id:(id at) doc) docs))

let answers t docs ({ search; prefix; beside; _ } : _ Text_way.t) ~scored =
  let document id = Docs.find docs (int_of_string id) in
  let lookup = Text_index.lookup search t.memory.table (fun id -> Some (document id)) in
  let answer ({ id; score; _ } : Text_index.found) =
    let doc = document id in
    if Matcher.matches beside doc then Some (int_of_string id, Scored.put (if scored then Some score else None) doc) else None
  in
  Seq.filter_map answer (Seq.unfold (fun (reading : Text_index.reading) -> reading.next lookup) (search.all ~prefix ~scored))
