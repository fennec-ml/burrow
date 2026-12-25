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

val plain : ?vars:Vars.t -> Bson.t -> t
(** The same with as much of {!Vocabulary} as is there. *)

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

val entered : t -> string list
(** Of the same kind: where something is made inside of something else. An array there gets it in each element, so with an empty one nothing is computed that
    could fail. *)

val only : string list -> t
(** These top-level fields, each named once. *)

val names : t -> string list option
(** The same if it is one of these. *)

val to_bson : t -> Bson.t
(** How to ask for it, if it {!copies} and has no [$elemMatch] and nothing that cuts an array. *)

val copies : t -> bool
(** Whether there is nothing in the result that was not in the document: who has its bytes need not decode it. *)

(** What becomes of a field.
    @canonical Burrow_core.Query.Projection.node *)
type node =
  | Keep
  | Drop
  | Compute of { run : Bson.t -> Bson.t; expr : Expr.t }  (** from the whole document; [run] lets others go on in between if there are many of them *)
  | Tree of tree  (** the same for each field inside of it *)
  | First of { inner : Selector.inner; found : Bson.t -> Bson.t }  (** the first element that meets this, also from the whole *)

(** The [nodes] have the order in which they were written, and [computes] says whether something in there is made.
    @canonical Burrow_core.Query.Projection.tree *)
and tree = private { nodes : (string * node) list; size : int; table : (string, node) Hashtbl.t option; computes : bool }

val tree : t -> tree
(** What it is made of, for who does the same without decoding a document. The fields that are not in there all have the same {!val-fate}. *)

val asked : t -> Selector.inner list
(** What each [$elemMatch] in it asks. *)

val shows : t -> string -> bool
(** Whether a top-level field can appear in the result. *)

(** What becomes of a field, there or not: it comes out as it went in, something in it is another, or it is gone, or another one is in its place.
    @canonical Burrow_core.Query.Projection.fate *)
type fate = Stays | Changes | Goes

val fate : t -> string -> fate
(** Also of what lies inside of one. A field that was no document has become one if something is made in it, and all other parts are missing then: so what a
    field is, see {!Path.kind}, stays only if nothing is made in it. A part with a number for a name can be an element, and changes with what is beside it. *)
