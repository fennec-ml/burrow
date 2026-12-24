(** What stands beside a key in an index, so that the entry can take the place of its document.

    A key is made of values, and at its end is what the document lies by. It does not say where that begins, nor which one a value is of those that are
    equal: [5], [5.0] and [NumberLong(5)] have the same bytes, and so have [null] and a field that is not there. That is said here, nearly always in
    a single byte.
    {[
      let spec = Query.Key.spec ~name:"n_1" Bson.(doc [ ("n", int 1) ])
      let doc = Bson.(doc [ ("_id", int 1); ("n", float 5.) ])
      let id = Query.Key_codec.encode (Bson.int 1)
      let beside = Beside.of_document spec Own ~id ~several:false ~cut:false doc
      let keys = (Query.Key.entries spec doc).keys
      let _ = List.map (fun key -> Beside.id ~key:(key ^ id) beside) keys (* [Some id] *)
    ]} *)

(** What the documents of a collection lie by. *)
type ids =
  | Numbers  (** in the order in which they came *)
  | Own  (** their [_id] *)
  | Collated  (** the same, with its texts as a collation has them *)
  | Rows  (** their [_id], and each is found by all the rows that are in it. Then nothing is said of the values *)

val longest_id : int
(** An id that takes so many bytes may have lost its end. *)

val of_document : Query.Key.spec -> ids -> id:string -> several:bool -> cut:bool -> Bson.t -> string
(** Beside every key that this document has in the index. One on [$**], or of more than 30 fields, says nothing of the values.
    @param id what it lies by, the end of these keys
    @param several whether there are more of them than one
    @param cut whether one of them has lost its end *)

val of_rows : id:string -> string
(** Beside every key of a document with [Rows]. *)

val id : key:string -> string -> string option
(** What the document lies by. There is always something, unless the file is damaged. *)
