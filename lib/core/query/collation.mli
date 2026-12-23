(** Text in the order of a language, as MongoDB's [collation] asks for it.
    {[
      let same_but_for_case = Query.Collation.of_bson (Bson.doc [ ("locale", Bson.str "en"); ("strength", Bson.int 2) ])
    ]}
    There is one idea to it: a text has a sort key, bytes that are in the order of the language as the texts are, and the same for
    those that the collation takes for equal. {!val-value} puts it in the place of every text in a value. The values that a query names go
    through it once, those of an index when it is written, and what compares them does not know of it.

    The orders themselves are in the library [burrow.collation], for they are more than all the rest of [burrow.core]. *)

type t = {
  document : Bson.t;  (** what {!to_bson} gives *)
  key : string -> string;  (** the sort key of a text *)
  letters : string array;  (** what C makes most of them from by itself, see lib/collation/collate.c; empty if it cannot *)
}
(** @canonical Burrow_core.Query.Collation.t *)

val of_bson : Bson.t -> t option
(** From [{locale: "en", strength: 2}] and its like. [None] is the order of the bytes, which is [{locale: "simple"}].
    @raise Refused.Refused where MongoDB refuses it, and (72) for all others where {!languages} are not known *)

val of_collection : Bson.t -> t option
(** The one that a collection or a view is made with. Some languages have their own way for what is not said, as capitals come first in
    Danish. MongoDB does not ask them here, but for [backwards]: so [{locale: "da"}] is not the same to a collection as to a query. *)

val to_bson : t -> Bson.t
(** With all that was not said, as MongoDB shows it. *)

val languages : (of_collection:bool -> Bson.t -> t option) ref
(** What these two ask. [Burrow_collation.install] sets it. *)

(** {2 In the place of a text}

    An operation without a collation has [None], and then nothing is replaced. *)

val value : t option -> Bson.t -> Bson.t
(** What a comparison sees of a value: sort keys instead of texts, however deep they are in it. Names of fields stay as they are. *)

val values : t option -> Bson.t list -> Bson.t list
(** {!val-value} of each. *)

val sorted : t option -> Bson.t -> Bson.t
(** What a sort sees of it. As with MongoDB a [Symbol], which hardly anybody has any more, is no text to it. *)

val entry : t option -> Bson.t -> Bson.t
(** What an index has of it.
    @raise Refused.Refused (201) for a [Symbol], as MongoDB does *)

val compare : t option -> Bson.t -> Bson.t -> int
(** {!Bson.compare} of what is seen of both. Who compares a value more than once takes {!value} of it before. *)

val has_text : Bson.t -> bool
(** Whether there is any in a value, for else it is the same with every collation. *)

val same : t option -> t option -> bool
