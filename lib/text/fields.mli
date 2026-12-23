(** Which strings of a document a text index is about, how much they count, and in what language they are.
    {[
      let fields = Fields.make ~weights:[ ("body", 1.); ("subject", 10.) ] ~language:(Option.get (Language.of_name "english")) ~override:"language" in
      Fields.iter fields mail (fun text ~weight language -> (* the subject with weight 1, the place of its weight, the body with weight 0 *) ())
    ]} *)

type t = private {
  counts : float array;  (** what a string counts, for each of the weights *)
  language : Language.t;  (** of documents that do not say theirs *)
  override : string;  (** the field in which a document, or a part of it, says it *)
  tree : tree;
}

and tree

val make : weights:(string * float) list -> language:Language.t -> override:string -> t
(** The weights by path. ["$**"] is every string there is, and counts 1. *)

val first_names : t -> string list option
(** The fields of a document that have to be known, or all of them. *)

val iter : t -> Bson.t -> (string -> weight:int -> Language.t -> unit) -> unit
(** In the order of the document. [weight] is a place in [counts].
    @raise Query.Refused.Refused for a language that there is not *)

val size : t -> Bson.t -> int
(** The bytes of all these strings.
    @raise Query.Refused.Refused as {!iter} *)

val same : t -> Bson.t -> Bson.t -> bool
(** Whether two documents have the same strings to it. *)
