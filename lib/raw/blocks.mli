(** An index of columns, as it lies in its table: of all documents of a collection the values of some fields, side by side and some hundred in a block. So
    whoever calculates with them need not go to the documents.

    A document that is written is only noted. What is noted goes into the blocks later, together with others, and nobody who reads them sees a difference.

    {[
      let t = Blocks.make (Array.map Query.Path.parse [| "town"; "stars" |]) in
      let rec fill from =
        let over = Blocks.gather t txn ~documents from in
        Blocks.put t txn table;
        if not over then fill (Blocks.last t ^ "\000")
      in
      fill "";
      Burrow_lmdb.put txn table (Blocks.noted id) (Blocks.note t document);
      while Blocks.pack t txn table ~most:1000 do () done
    ]} *)

type t
(** Which fields they are, and some memory for whoever writes: that is one at a time. *)

val make : Query.Path.t array -> t

val numbers : Query.Path.t array -> Query.Path.t array -> int array
(** Of an index of the first ones, the places of the others in it: -1 for one that it does not have. *)

(** {2 What is written} *)

val noted : string -> string
(** The key of what is noted of the document that lies by this one. *)

val note : t -> string -> string
(** What is to be noted of this encoded document. *)

val note_of : t -> Raw.t -> string
(** The same of one that lies in its table. If it was the same before nothing has to be noted. *)

val gone : string
(** What is to be noted of one that is not there any more. *)

val notes : Burrow_lmdb.txn -> Burrow_lmdb.dbi -> int
(** So many there are. *)

val pack : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> most:int -> bool
(** Brings some of them into their blocks, until there are no more than [most] or it takes some milliseconds. Whether there are more. *)

(** {2 Made of all documents} *)

val gather : t -> Burrow_lmdb.txn -> documents:Burrow_lmdb.dbi -> string -> bool
(** Makes the next blocks of the documents from this key on, or from the first one if it is empty. Whether these were the last. Others can write meanwhile, if
    they note it. *)

val last : t -> string
(** The key of the last document in them. *)

val put : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> unit
(** Writes them down. *)

(** {2 Whether it is right} *)

type findings = {
  missing : int;  (** documents that it does not have *)
  extra : int;  (** those that it has, and nobody else *)
  wrong : int;  (** those of which it says something else *)
  notes : int;
  first : string;  (** the key of the first one of all these *)
  over : bool;  (** this block was the last one *)
}

val check : t -> Burrow_lmdb.txn -> Burrow_lmdb.dbi -> documents:Burrow_lmdb.dbi -> string -> findings
(** Looks at the block that begins with this key, or at the first one if it is empty. The next one begins with {!last}. *)
