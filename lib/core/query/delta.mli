(** What an update changed in a document.

    {[
      let change = Query.Modifier.compile (Bson.doc [ ("$inc", Bson.doc [ ("stock.shoes", Bson.int 1) ]) ]) in
      let after = Query.Modifier.apply change before in
      Option.map Query.Delta.describe (Query.Modifier.delta change ~before ~after)
    ]}
    is [{updatedFields: {"stock.shoes": 5}, removedFields: [], truncatedArrays: []}], if there were four before. *)

type t = Bson.t
(** As MongoDB has it in its log: [{d: {gone: false}, u: {changed: 1}, i: {added: 1}, sinside: {...}}] for the fields of a
    document, and [{a: true, l: 3, u0: "changed", s1: {...}}] for the elements of an array, which had more than 3 before. *)

type change =
  | Gone
  | Is of Bson.t  (** it had another value *)
  | New of Bson.t  (** in a place where nothing was, which is behind all others *)
  | Within of t

val fields : (string * change) list -> t

val elements : ?length:int -> (int * change) list -> t
(** @param length of an array that is shorter now *)

val between : before:Bson.t -> after:Bson.t -> t option
(** Of a document and the one it became, by the fewest changes that MongoDB finds. [None] if they are not much shorter than
    the new document: it is a replacement then. *)

val apply : t -> Bson.t -> Bson.t
(** Changes the document as it was changed then.
    @raise Invalid_argument if that was another one *)

val describe : ?expanded:bool -> t -> Bson.t
(** The [updateDescription] of a change stream.
    @param expanded with [disambiguatedPaths], as [showExpandedEvents] asks for it *)
