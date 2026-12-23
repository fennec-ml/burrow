open Burrow
open Query

let at_a_time = 1000

let copy ask (from, tx, c) (there, tx') name =
  let target = Engine.collection there name in
  Engine.create_collection there ~tx:tx' target ?validation:(Engine.validation c) ~images:(Engine.has_images c) ~kind:(Engine.kind c) ();
  List.iter (fun spec -> Engine.create_indexes there ~tx:tx' target [ spec ]) (Engine.indexes ~tx c);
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
  (* change streams tell it as it is done: first there is one with a name of its own *)
  let write tx' =
    if (not replace) && Engine.collection_opt target ~tx:tx' into <> None then Refused.refuse 48 "target namespace exists";
    let meanwhile = "tmp" ^ Id.random_id ~n:5 () ^ ".renameCollection" in
    Engine.unchecked tx' (fun tx' -> Engine.verbatim tx' (fun tx' -> copy ask (from, tx, c) (target, tx') meanwhile));
    Engine.rename_collection target ~tx:tx' ~replace meanwhile ~into
  in
  match
    Engine.together target ~alone:true write;
    Engine.drop_collection from ~tx (Engine.name c);
    Engine.commit_txn from tx
  with
  | () -> ()
  | exception e -> Engine.abort_txn from tx; raise e
