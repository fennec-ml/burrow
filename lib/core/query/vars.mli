(** What a query is read with, beside its own text: variables, a collation, and whether documents have a score.

    {[
      let vars = Vars.make [ ("limit", ref (Bson.int 5)) ] ~collation:(Bson.doc [ ("locale", Bson.str "en"); ("strength", Bson.int 2) ]) in
      Matcher.compile ~vars selector
    ]} *)

type t = {
  named : (string * Bson.t ref) list;  (** variables, as [$lookup] gives them to its pipeline. The first with a name counts. *)
  fixed : (string * Bson.t) list;  (** and behind them those that are the same for all documents, as [let] gives them to a command. An index can find those. *)
  collation : Collation.t option;  (** what texts are compared by, and [None] for their bytes *)
  said : bool;  (** the query says which one, so that it does not matter what its collection has *)
  scored : bool;  (** see {!Scored} *)
}

val none : t

val make : ?collation:Bson.t -> (string * Bson.t ref) list -> t
(** @raise Refused.Refused for a collation that is none *)

val collated : Bson.t option -> t -> t
(** With the collation that a query says, if it says one. As with MongoDB [{}] says nothing, and [{locale: "simple"}] says that there is
    to be none. *)

val within : Collation.t option -> t -> t
(** In a collection with this one, which counts where the query says none. *)

val and_ : (string * Bson.t ref) list -> t -> t
(** With these variables before the others. *)
