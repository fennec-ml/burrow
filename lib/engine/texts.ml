open Query

type change = { text : Text_index.t; now : Text_index.document option }

let of_change (index : Catalog.index) ~id ?before ?after () =
  let change text = Option.map (fun now -> { text; now }) (Key.text_change index.spec text ~id ?before ?after ()) in
  Option.bind index.spec.text change

let write (w : [ `W ] Catalog.work) (index : Catalog.index) ~id { text; now } =
  w.texts <- Text_writer.add w.texts w.txn (Catalog.to_write index) text ~id now

let enter (w : [ `W ] Catalog.work) (index : Catalog.index) ~id doc =
  let is_new (text : Text_index.t) = Option.is_none (text.number (Text_writer.table w.txn (Catalog.to_read w index)) id) in
  let enter text = Option.iter (fun it -> write w index ~id { text; now = Some it }) (Key.text_document index.spec text ~id doc) in
  Option.iter (fun text -> if is_new text then enter text) index.spec.text

let tidy (w : [ `W ] Catalog.work) (index : Catalog.index) =
  let tidy (text : Text_index.t) =
    Catalog.write_texts w;
    text.tidy (Text_writer.writable w.txn (Catalog.to_write index))
  in
  Option.fold ~none:true ~some:tidy index.spec.text
