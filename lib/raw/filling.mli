(** Entries of an index: taken from the documents of a scan, sorted, and put into its table in the order of their keys. One after
    the other they would each look for their place from the root, and leave pages that are two thirds full. *)

type t

val create : unit -> t

val clear : t -> unit
(** Forgets the entries, but not who is left out. *)

(** {2 Taking them in} *)

val take : t -> Scan.t -> Query.Key.spec -> Beside.ids -> Raw.t list
(** The entries of the next batch of documents, but for those that it gives back: C cannot decide what they have, or whether they
    are in a partial index. *)

val add : t -> key:string -> id:string -> beside:string -> unit
(** An entry of one of those. *)

val last : t -> string
(** The key of the last document that was taken or given back. *)

val arrays : t -> int -> int list
(** For so many fields, where in the paths there were arrays, as [Query.Key.entries] says it; [[]] if there were none. *)

val count : t -> int
val keep : t -> int -> unit
(** Only so many, the first ones. *)

val bytes : t -> int
(** What they take in memory. *)

(** {2 Putting them down}

    While they are sorted, other threads go on.
    @raise Burrow_lmdb.Error with the number of the system's error if a file cannot be written *)

val put_aside : t -> dir:string -> unit
(** Moves them into a file there, which no one sees and which is gone with this, so that there is room for more. *)

val arrange : t -> dir:string -> unit
(** After the last ones: brings them all into the order of their keys. *)

type next = Done | More | Twice  (** a key that may be there once only, {!now} *)

val put : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> unique:bool -> next
(** The next thousands of them. *)

val now : t -> string * string
(** The key of the last one, and that of its document. *)

(** {2 What is written in one transaction} *)

val take_new : t -> Query.Key.spec -> Beside.ids -> id:string -> string -> bool
(** The entries of an encoded document that is about to be written. [false] if C cannot decide what they are: they are to be
    {!add}ed then. *)

val take_rows : t -> Query.Key.spec -> id:string -> common:string -> string -> bool
(** The same of a document that has several rows, and is found by the entries of each of them. They come as an array of BSON. To the index each is a document with
    the fields that all have in [common], an encoded document, and with its own ones in [data]. *)

val taken : t -> int
(** How many entries it has. *)

val back : t -> unit
(** The document that was taken last is not written after all. *)

val lose : t -> key:string -> id:string -> unit
(** This entry goes. *)

val put_down : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> unit
(** Puts down what came in, in the order of the keys, and takes away what goes. If both was said of an entry, what was said last
    counts. Nothing is in here afterwards. *)

(** {2 Others who write meanwhile} *)

val leave_out : t -> string -> unit
(** The document with this key has been written, so that its entries here may be old: they are passed over. *)

val left_out : t -> string list
