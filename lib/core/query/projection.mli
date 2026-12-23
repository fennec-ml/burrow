(** Which fields of a document to give back: the [projection] of a find, and the stages [$project], [$addFields] and [$unset].

    Fields can be kept ([{name: 1}]), left out ([{secret: 0}]), computed ([{total: {$add: ["$a", "$b"]}}]), and arrays cut
    with [$slice], [$elemMatch] and [emails.$]. *)

type t

val none : t
(** Gives documents back as they are. *)

val compile : ?vars:Expr.vars -> Bson.t -> t
(** Of a find.
    @raise Refused.Refused where MongoDB does: keeping one field and leaving out another *)

val project : ?vars:Expr.vars -> ?late:bool -> Bson.t -> t
(** [$project], which has neither [$elemMatch] nor [emails.$], and the [$slice] of expressions. For [late] see {!Expr.compile}. *)

val choose : Bson.t -> t
(** That of a wildcard index, which computes nothing. *)

val add_fields : ?vars:Expr.vars -> ?late:bool -> Bson.t -> t
val remove : string list -> t

val apply : ?position:int -> t -> Bson.t -> Bson.t
(** For [position] see below. *)

val in_turn : t list -> Bson.t -> Bson.t
(** Several {!add_fields}, one after the other. What a later one finds for a field comes to where an earlier one had it, even if
    that one found nothing. *)

val positional : t -> bool

val position : t -> Matcher.t Lazy.t -> Bson.t -> int option
(** The element that [emails.$] stands for in a document that this selector lets through. It is compiled only if somebody asks.
    @raise Refused.Refused if the selector is about more than single fields *)

val fields : t -> string list option
(** The top-level fields it reads; [None] for the whole document. *)

val shows : t -> string -> bool
(** Whether a top-level field can appear in the result. *)

val keeps : t -> string -> bool
(** Whether a top-level field comes out as it went in, there or not. *)
