open Burrow
open Query

let at_a_time = 1000

let copy ask (from, tx, c) (there, tx') name =
  let target = Engine.collection there name in
  Engine.create_collection there ~tx:tx' target ?validation:(Engine.validation c) ~kind:(Engine.kind c) ();
  List.iter (Engine.create_index there ~tx:tx' target) (Engine.indexes ~tx c);
  let documents = Engine.cursor from c (Bson.doc []) in
  while not (Engine.at_end documents) do
    let some = Engine.next ~tx ~pace:(Ask.pace ask) documents at_a_time in
    List.iter (Result.iter_error raise) (Engine.insert_many there ~tx:tx' target some)
  done

(* Two that go opposite ways would each have one writer and wait for the other. *)
let one_at_a_time = Eio.Mutex.create ()

let move ask from c ~into:(there, into) ~replace =
  let target = Ask.engine there in
  Eio.Mutex.use_ro one_at_a_time @@ fun () ->
  let tx = Engine.begin_txn from in
  let write tx' =
    let copy name = Engine.unchecked tx' (fun tx' -> Engine.verbatim tx' (fun tx' -> copy ask (from, tx, c) (target, tx') name)) in
    if Engine.collection_opt target ~tx:tx' into = None then copy into
    else if not replace then Refused.refuse 48 "target namespace exists"
    else begin
      let meanwhile = "tmp" ^ Id.random_id ~n:5 () ^ ".renameCollection" in
      copy meanwhile;
      Engine.rename_collection target ~tx:tx' ~replace meanwhile ~into
    end
  in
  match
    Engine.together target ~alone:true write;
    Engine.drop_collection from ~tx (Engine.name c);
    Engine.commit_txn from tx
  with
  | () -> ()
  | exception e -> Engine.abort_txn from tx; raise e
