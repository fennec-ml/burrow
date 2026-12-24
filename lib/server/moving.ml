open Burrow
open Query

let at_a_time = 1000

let copy ask (from, tx, c) (there, tx') name =
  let target = Creating.copy there ~tx:tx' c name in
  List.iter (fun spec -> Engine.create_indexes there ~tx:tx' target [ spec ]) (Engine.indexes ~tx c);
  let documents = Engine.cursor from c (Bson.doc []) in
  while not (Engine.at_end documents) do
    let some = Engine.next ~tx ~pace:(Ask.pace ask) documents at_a_time in
    List.iter (Result.iter_error raise) (Engine.insert_many there ~tx:tx' target some)
  done

let move ask from c ~into:(there, into) ~replace =
  let target = Ask.engine there in
  Engine.in_all [ target; from ] @@ fun session ->
  let tx = session from and tx' = session target in
  if (not replace) && Engine.collection_opt target ~tx:tx' into <> None then Refused.refuse 48 "target namespace exists";
  (* change streams tell it as it is done: first there is one with a name of its own *)
  let meanwhile = "tmp" ^ Id.random_id ~n:5 () ^ ".renameCollection" in
  Engine.unchecked tx' (fun tx' -> Engine.verbatim tx' (fun tx' -> copy ask (from, tx, c) (target, tx') meanwhile));
  Engine.rename_collection target ~tx:tx' ~replace meanwhile ~into;
  Engine.drop_collection from ~tx (Engine.name c)
