(** Conditions over the fields of a type.

    {[
      let _ = Db.find orders ~where:Order.([%q (not paid) && total >= 10.]) ()
      let _ = Db.find orders ~where:Filter.[ eq Order.Fields.paid false; gte Order.Fields.total 10. ] ()
    ]}

    The second line is what the first one stands for. In [[%q …]] there are [=], [<>], [<], [<=], [>], [>=], [&&], [||], [not], [true] and [false],
    a [bool] field by itself, [List.mem field values], [has list value], [contains field typed] and [field =~ "^re"]. A field of an embedded type is [author.name].

    They compare what the type reads. A document without the field is read as [None], as an empty list or as the default of the field, and is found by that:
    [[%q city = None]]. *)

type t = (string * Bson.t) list

val eq : 'a Sift.field -> 'a -> t
val ne : 'a Sift.field -> 'a -> t
val lt : 'a Sift.field -> 'a -> t
val lte : 'a Sift.field -> 'a -> t
val gt : 'a Sift.field -> 'a -> t
val gte : 'a Sift.field -> 'a -> t

val in_ : 'a Sift.field -> 'a list -> t
(** It is one of these. *)

val nin : 'a Sift.field -> 'a list -> t
(** It is none of these. *)

val exists : _ Sift.field -> bool -> t
(** Whether the document has the field at all. *)

(** {1 Texts} *)

val contains : string Sift.field -> string -> t
(** The text has this in it, whatever the case: for what somebody has typed into a search. [*] and [(] are only signs in it. Every document, if nothing is
    typed yet. *)

val regex : ?opts:string -> string Sift.field -> string -> t
(** The text matches a pattern, with the [opts] of MongoDB, as ["i"]. What somebody has typed is no pattern: see {!contains}. *)

(** {1 Lists} *)

val has : 'a list Sift.field -> 'a -> t

val contains_all : 'a list Sift.field -> 'a list -> t
(** It has all of these in it. So any list does, if there are none. *)

val size : _ list Sift.field -> int -> t

(** {1 Several} *)

val all : t list -> t
(** Every document, if there are none. *)

val any : t list -> t
(** No document, if there are none. *)

val not_ : t -> t

val none : t
(** No document has this: the answer to somebody who may see none. *)

(** {1 As the database takes it} *)

val raw : Bson.t -> t
(** For an operator that has no function here, as [{name: {$type: "string"}}].
    Raises [Invalid_argument] for what is no document: it would match everything. *)

val to_bson : t -> Bson.t
