(** All commands. Who may give them is in {!Access}. *)

type kind = Reads | Writes | Perhaps_writes of (Ask.t -> bool)  (** what it says decides *)

type transaction =
  | Inside  (** can be a statement of one *)
  | Ends  (** ends one *)
  | Outside of string  (** is refused in one, with this text *)

type t = private {
  name : string;
  also : string list;  (** other names that it has *)
  kind : kind;
  about : Ask.t -> string list;  (** the databases that it is about; none if it goes on with a cursor or a transaction, which know theirs *)
  admin : bool;  (** is only asked of the database [admin] *)
  levels : Concerns.levels;
  transaction : transaction;
  retryable : bool;  (** is done once, however often it comes with the same number *)
  counts : Counts.kind option;  (** for {!Counts}; none if it counts by itself *)
  fields : Fields.t;
  run : Ask.t -> Answer.t;
}

val find : string -> t option
(** By any of its names. *)

val all : unit -> t list
(** By their names. *)
