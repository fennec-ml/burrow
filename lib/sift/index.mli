(** The indexes of a type, declared once beside it.

    {[
      module Member = struct
        type t = { id : string; email : string; team : string; seats : int; joined : int64 } [@@deriving collection ~name:"members"]

        let () = [%index unique email; team; desc joined; (team, desc seats); columns (team, seats)]
      end

      let () = Collection.index Order.collection Index.[ unique (asc Order.Fields.item) ]
    ]}

    The last line is what [[%index unique item]] writes. {!Typed.Make.open_} makes those that are not there yet, and removes those that were declared once and are no
    longer. It knows them by their names, which begin with [fx_], and leaves all others alone. *)

type t

val asc : _ Sift.field -> t
val desc : _ Sift.field -> t

val compound : t list -> t
(** Of several fields, in this order. *)

val unique : t -> t
(** No two documents have the same value there. An option that is [None] and an empty list are no value: there may be any number of documents without one. *)

val columns : t list -> t
(** These fields of all documents, side by side. It finds no document, but a count, a sum and a group that ask for nothing else are answered out of it
    without reading the documents. On a MongoDB server there is no such index, and the answers are the same. *)

(** {1 For whoever makes them} *)

val name : t -> string

val is_declared : string -> bool
(** Whether an index of this name was made for a declaration. *)

val keys_bson : t -> Bson.t
(** As [{email: 1}]. *)

val is_unique : t -> bool

val partial : t -> Bson.t option
(** Which documents a unique index speaks of, if not of all: those with a value in each field that may be without one. *)

val options : t -> (string * Bson.t) list

val taken_in : t list -> string -> string option
(** [taken_in indexes why]: the field whose value another document has already, going by what the database says of it, which names the index. Of several
    fields it is the last, as the slug in [unique (team, slug)]. *)
