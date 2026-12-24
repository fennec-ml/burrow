(** The documents that have these values in a field, for who has many of them to look for and wants to know which has which.

    {[
      let key name = Query.Key_codec.encode (Bson.str name) in
      let found = Keyed.find txn { records; entries = Some table } ~pace:ignore ~most:max_int ~goes_on:(Fun.const true) [| key "ada"; key "bob" |] in
      List.length found.(0) (* as many documents as belong to ada *)
    ]} *)

type way = {
  records : Burrow_lmdb.dbi;
  entries : Burrow_lmdb.dbi option;  (** of an index, of which the keys are the beginnings; without them they are those of the records *)
}

val find : Burrow_lmdb.txn -> way -> pace:(unit -> unit) -> most:int -> goes_on:(int -> bool) -> string array -> Raw.t list array
(** For each of these keys, which come in their order and none of them twice, the documents of the entries that begin with it, in the order of these. A document
    comes as often as it has such entries.

    It ends once all that it has found has more than so many bytes, and then it is only for the first ones of the keys.
    @param goes_on is asked if that is so in the midst of what there is for a key: whether to find all of it nevertheless, or to leave it out
    @param pace is called again and again, for it can take long *)
