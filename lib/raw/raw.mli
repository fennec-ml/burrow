(** Documents as they lie in the file of LMDB, read by C without a copy.

    A {!t} is a place in the map. It is good as long as the transaction that found it lasts, but if that has written into the collection
    only until its next write.
    What MongoDB's language means is defined by {!Burrow_core}, in OCaml. The C here reads the same values and selectors, does
    what is frequent, and leaves the rest to it. *)

type t = {
  key : int;  (** the address of the record's key, which is the encoded [_id] *)
  key_size : int;
  at : int;  (** the address of the document *)
  size : int;
  sure : bool;  (** the selector lets it through; if not, only {!Burrow_core.Query.Matcher.matches} can say *)
}

val find : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> string -> t option
(** The record with this key. *)

val decode : ?only:string list -> t -> Bson.t
(** As {!Burrow_core.Codec.decode}, or only what is at these paths and on the way there: there all is as it is in the whole document, see
    {!Burrow_core.Query.Path.type-tree}, and everywhere else can be more than that. For several documents it is given the paths once. *)

val names : string array
(** The names of fields that came by last, which C makes only once. *)

val value : at:int -> size:int -> kind:int -> Bson.t
(** Some value inside of one, by its type in BSON; 0 for none is null. *)

val test : Query.Matcher.t -> Query.Selector.test
(** What {!Scan} and {!Near} are to ask: the selector's own test, unless it is nested so deeply that C has to leave it to OCaml. *)

val is_shallow : Query.Selector.inner -> bool
(** Whether C can ask this: it calls itself for each level of a condition, and a thread can have a small stack. *)

val ask : Query.Selector.test -> t -> bool option
(** What C says of a single document, if it knows. *)

val scripted : Query.Matcher.t -> (t -> bool) option
(** If there is a [$where] in it: whether a document matches. The function reads the document where it lies. *)

val document : t -> string
(** The bytes of the document. *)

val key : t -> string

val held : unit -> int
(** The bytes that this domain holds here, in the queries that it has begun and not ended: more or less, for they can go on in another one. *)
