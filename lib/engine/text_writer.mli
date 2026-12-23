(** The words of documents on their way into the text indexes. An index takes many documents at a time with much less work than one by one: what a transaction
    writes waits until there is enough of it, somebody searches, or the transaction ends.

    {[
      let waiting = Text_writer.add Text_writer.none txn index.table text ~id (Some mail) in
      Text_writer.write waiting;
      (search.all ~prefix:"" ~scored:false).next (Query.Text_index.lookup search (Text_writer.table txn index.table) document)
    ]} *)

val table : _ Store.txn -> Store.db -> Query.Text_index.table
(** Where an index has its words. Nothing can be put there. *)

val writable : [ `W ] Store.txn -> Store.db -> Query.Text_index.table

type t
(** What waits. *)

val none : t

val add : t -> [ `W ] Store.txn -> Store.db -> Query.Text_index.t -> id:string -> Query.Text_index.document option -> t
(** From now on the index has this document or, with [None], none with this id. *)

val write : t -> unit
(** All that waits is where it belongs. *)

val within : t -> [ `W ] Store.txn -> t
(** The same for a child of the transaction, or for its parent once the child has succeeded. *)

val without : t -> Store.db -> t
(** For an index that is gone. *)
