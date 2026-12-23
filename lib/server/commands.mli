(** All commands, and what each of them needs. *)

type access =
  | Anyone  (** who has logged in, if one has to *)
  | Of_reader
  | Of_writer
  | Of_either of (Ask.t -> bool)  (** of a writer, if this says so *)

type transaction =
  | Inside  (** can be a statement of one *)
  | Ends  (** ends one *)
  | Outside of string  (** is refused in one, with this text *)

type t = private {
  name : string;
  also : string list;  (** other names that it has *)
  access : access;
  about : Ask.t -> string list;  (** the databases that one has to have access to *)
  admin : bool;  (** is only asked of the database [admin] *)
  reads : bool;  (** can have every [readConcern] *)
  transaction : transaction;
  retryable : bool;  (** is done once, however often it comes with the same number *)
  counts : Counts.kind option;  (** for {!Counts}; none if it counts by itself *)
  fields : Fields.t;
  run : Ask.t -> Answer.t;
}

val find : string -> t option
(** By any of its names. *)
