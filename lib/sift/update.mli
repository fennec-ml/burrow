(** Changes to documents, over the fields of a type.

    {[
      let _ = Db.update orders ~where:Order.([%q id = "a1"]) Order.([%set paid = true; total = 38.5])
      let _ = Db.update orders ~where:Order.([%q id = "a1"]) Update.(all [ set Order.Fields.paid true; inc_f Order.Fields.total 5. ])
    ]}

    New values meet the checks of their field: {!to_bson}, and with it each update, raises {!Sift.Invalid} with all that is wrong. *)

type t

val set : 'a Sift.field -> 'a -> t
(** A [None] and an empty list take the field away, as they do when the whole value is saved. *)

val unset : _ Sift.field -> t

val set_on_insert : 'a Sift.field -> 'a -> t
(** Only if an upsert makes the document. *)

val rename : 'a Sift.field -> to_:'a Sift.field -> t

(** {1 Numbers} *)

val inc : int Sift.field -> int -> t
val inc_f : float Sift.field -> float -> t
val mul : int Sift.field -> int -> t
val mul_f : float Sift.field -> float -> t

val min : 'a Sift.field -> 'a -> t
(** Sets it only if this is less than what is there. *)

val max : 'a Sift.field -> 'a -> t
(** Sets it only if this is more than what is there. *)

(** {1 Lists} *)

val push : 'a list Sift.field -> 'a -> t

val add_to_set : 'a list Sift.field -> 'a -> t
(** {!push}, unless it is in there already. *)

val pull : 'a list Sift.field -> 'a -> t
(** Takes it out, however often it is in there. *)

val pull_all : 'a list Sift.field -> 'a list -> t
val pop_first : _ list Sift.field -> t
val pop_last : _ list Sift.field -> t

(** {1 Whole values} *)

val between : 'a Sift.t -> 'a -> 'a -> t
(** [between Order.codec before after]: what has to change to get from one value to the other, and nothing else. So what somebody else has changed meanwhile, in
    another field, stays. *)

val whole : 'a Sift.t -> Bson.t -> t
(** Makes a document this value, which is given as its type writes it. The [_id] stays, and so do fields that the type does not know. *)

(** {1 Several} *)

val all : t list -> t
(** With none of them nothing happens to the documents. *)

(** {1 As the database takes it} *)

val raw : Bson.t -> t
(** For an operator that has no function here, as [{$bit: {flags: {or: 4}}}].
    Raises [Invalid_argument] for a whole document, for which there is {!whole}, and for a pipeline *)

val to_bson : t -> Bson.t
(** @raise Sift.Invalid for new values that their fields do not allow *)
