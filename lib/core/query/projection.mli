(** Which fields of a document to give back: the [projection] of a find, and the stages [$project], [$addFields] and [$unset].

    Fields can be kept ([{name: 1}]), left out ([{secret: 0}]), computed ([{total: {$add: ["$a", "$b"]}}]), and arrays cut
    with [$slice], [$elemMatch] and [emails.$].

    {[
      let public = Query.Projection.compile Bson.(doc [ ("password", int 0) ]) in
      List.map (Query.Projection.apply public) users
    ]} *)

type t

val none : t
(** Gives documents back as they are. *)

val compile : ?vars:Vars.t -> Bson.t -> t
(** Of a find.
    @raise Refused.Refused where MongoDB does: keeping one field and leaving out another *)

val project : ?vars:Vars.t -> ?late:bool -> Bson.t -> t
(** [$project], which has neither [$elemMatch] nor [emails.$], and the [$slice] of expressions. For [late] see {!Expr.compile}. *)

val choose : Bson.t -> t
(** That of a wildcard index, which computes nothing. *)

val add_fields : stage:string -> ?vars:Vars.t -> ?late:bool -> Bson.t -> t
(** [$addFields], or by whichever name the stage goes. *)

val remove : string list -> t
(** [$unset]. *)

val apply : ?position:int -> t -> Bson.t -> Bson.t
(** [position] is the array element that [emails.$] stands for; see {!Matcher.position}. *)

val in_turn : t list -> Bson.t -> Bson.t
(** Several {!add_fields}, one after the other. What a later one finds for a field comes to where an earlier one had it, even if
    that one found nothing. *)

val positional : t -> bool

val paths : t -> string list option
(** What it reads, see {!Expr.paths}; [None] for the whole document. *)

val fields : t -> string list option
(** The top-level fields among them. *)

(** @canonical Burrow_core.Query.Projection.copied *)
type copied = Only of string list | Without of string list

val copied : t -> copied option
(** The names of the top-level fields that the result consists of, or of those that are left out, if all others are there as they were. *)

val shows : t -> string -> bool
(** Whether a top-level field can appear in the result. *)

val keeps : t -> string -> bool
(** Whether a top-level field comes out as it went in, there or not. *)
