(** Which index answers a [$text], and what its documents still have to meet.

    {[
      (* { boxId: 7, unread: true, $text: { $search: "invoice" } } with an index on { boxId: 1, subject: "text" } *)
      let way = Query.Text_way.choose Fun.id [ words ] selector (Option.get (Query.Matcher.text selector)) in
      Query.Matcher.matches way.beside (Bson.doc [ ("unread", Bson.bool true) ])
    ]} *)

type 'i t = {
  index : 'i;
  search : Text_index.search;
  met : (string * Bson.t) list;  (** what the selector says of the fields before the texts, *)
  prefix : string;  (** and that as {!Text_index.type-document} has it *)
  beside : Matcher.t;  (** the rest of what it says *)
}
(** @canonical Burrow_core.Query.Text_way.t *)

val index_of : ('i -> Key.spec) -> 'i list -> 'i * Text_index.t
(** The one for texts.
    @raise Refused.Refused (27) if there is none *)

val choose : ('i -> Key.spec) -> 'i list -> Matcher.t -> Matcher.text -> 'i t
(** Among all indexes of a collection.
    @raise Refused.Refused
      with 27 if none is for texts, 2 for a language that there is not, and 291 if the index is hidden, a field before the texts has no value or a
      document could match that is not in the index *)
