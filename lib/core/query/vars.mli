(** What a query is read with, beside its own text: variables, a collation, and what [$meta] can say.

    {[
      let vars = Query.Vars.make [ ("limit", ref (Bson.int 5)) ] ~collation:(Bson.doc [ ("locale", Bson.str "en"); ("strength", Bson.int 2) ]) in
      Query.Matcher.compile ~vars selector
    ]} *)

(** What there is to know of a document beside its fields. *)
type meta =
  | Unknown  (** nothing has found out anything of it, and it is a mistake to ask *)
  | Scores  (** how well it answers a [$text], see {!Scored} *)
  | Missing  (** there is nothing, but it is no mistake to ask: in the pipeline of an update, and in the [$expr] of a selector *)

type t = {
  named : Bson.t ref Map.Make(String).t;  (** variables, as [$lookup] gives them to its pipeline *)
  fixed : bool;  (** they keep the values that they have as long as anybody uses what is compiled with them, so that they are constants *)
  collation : Collation.t option;  (** what texts are compared by, and [None] for their bytes *)
  said : bool;  (** the query says which one, so that it does not matter what its collection has *)
  meta : meta;
}
(** @canonical Burrow_core.Query.Vars.t *)

val none : t

val make : ?collation:Bson.t -> (string * Bson.t ref) list -> t
(** Of variables with the same name the last one counts.
    @raise Refused.Refused for a collation that is none *)

val collated : Bson.t option -> t -> t
(** With the collation that a query says, if it says one. As with MongoDB [{}] says nothing, and [{locale: "simple"}] says that there is
    to be none. *)

val within : Collation.t option -> t -> t
(** In a collection with this one, which counts where the query says none. *)

val and_ : ?fixed:bool -> (string * Bson.t ref) list -> t -> t
(** With these variables, and in the place of those that have the same names. All of them can change, unless it is said that they are [fixed]. *)

val find : t -> string -> Bson.t ref option
