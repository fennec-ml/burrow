open Query

let read_only _ = invalid_arg "Texts: this one is to be read"

let table txn db : Text_index.table =
  { find = Store.get txn db; from = (fun key -> Store.entries_of txn db { lo = key; hi = None }); put = (fun _ -> read_only); remove = read_only }

let writable txn db = { (table txn db) with put = Store.put txn db; remove = (fun key -> ignore (Store.del txn db key)) }

module Ids = Map.Make (String)

type index = { db : Store.db; table : Text_index.table; text : Text_index.t; documents : Text_index.document option Ids.t }
type t = { indexes : index list; bytes : int }

let none = { indexes = []; bytes = 0 }

let write { indexes; _ } =
  let write { table; text; documents; _ } =
    text.write table ~gone:(List.map fst (Ids.bindings documents)) ~come:(List.filter_map snd (Ids.bindings documents))
  in
  List.iter write indexes

(* An index makes one part of so much text, and a document counts even if it has none. *)
let enough = 4 * 1024 * 1024

let size = function Some (document : Text_index.document) -> 256 + document.size | None -> 256

let add t txn db text ~id document =
  let mine, others = List.partition (fun index -> index.db = db) t.indexes in
  let index = match mine with index :: _ -> index | [] -> { db; table = writable txn db; text; documents = Ids.empty } in
  let t = { indexes = { index with documents = Ids.add id document index.documents } :: others; bytes = t.bytes + size document } in
  if t.bytes < enough then t else begin write t; none end

let within t txn = if t == none then t else { t with indexes = List.map (fun index -> { index with table = writable txn index.db }) t.indexes }
let without t db = if t == none then t else { t with indexes = List.filter (fun index -> index.db <> db) t.indexes }
