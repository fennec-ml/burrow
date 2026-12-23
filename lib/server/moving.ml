open Burrow
open Query

(* a copy, so that what is large is not in memory at once *)
let docs = 10_000
let bytes = 16 * 1024 * 1024

let copy ~pace e tx c there tx_there target =
  Engine.create_collection there ~tx:tx_there target ?validation:(Engine.validation c) ~kind:(Engine.kind c) ();
  let cursor = Engine.cursor e c (Document []) in
  let insert these tx = List.iter (function Ok _ -> () | Error e -> raise e) (Engine.insert_many there ~tx target (List.map Codec.decode these)) in
  let rec go () =
    match Engine.next_encoded ~tx ~pace cursor ~docs ~bytes with
    | [] -> ()
    | these -> Engine.unchecked tx_there (fun tx -> Engine.verbatim tx (insert these)); go ()
  in
  go ();
  List.iter (Engine.create_index there ~tx:tx_there ~pace target) (Engine.indexes ~tx c)

(* Two that go in opposite directions would wait for each other, were they not to begin with the same database. *)
let both (db, e) (other, there) =
  let begin_both a b =
    let tx = Engine.begin_txn a in
    match Engine.begin_txn b with tx_b -> (tx, tx_b) | exception e -> Engine.abort_txn a tx; raise e
  in
  if db < other then begin_both e there else let tx_there, tx = begin_both there e in (tx, tx_there)

let move ~pace (db, e, c) ~into:(other, there, into) ~replace =
  let tx, tx_there = both (db, e) (other, there) in
  try
    let is_taken = Engine.collection_opt there ~tx:tx_there into <> None in
    if is_taken && not replace then Refused.refuse 48 "target namespace exists";
    (* what is there stays until all has come *)
    let name = if is_taken then Printf.sprintf "tmp%s.renameCollection" (Id.random_id ~n:5 ()) else into in
    copy ~pace e tx c there tx_there (Engine.collection there name);
    if is_taken then Engine.rename_collection there ~tx:tx_there ~replace name ~into;
    Engine.drop_collection e ~tx (Engine.name c);
    Engine.commit_txn there tx_there;
    Engine.commit_txn e tx
  with failure -> Engine.abort_txn there tx_there; Engine.abort_txn e tx; raise failure
