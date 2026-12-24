(** Commands that write documents.

    The statements of a command, and each document of an [insert] is one, share a commit as far as others do not have to wait
    for it. If one is refused the others are done all the same, unless they come after it and the command is [ordered]. *)

open Burrow

type did = Retries.result = { n : int; modified : int; upserted : Bson.t option }

type into
(** A collection to write to, which may not be there yet. *)

type statement = private {
  index : int;  (** its place in the command *)
  what : string;  (** ["insert"], ["update"] or ["delete"] *)
  into : into;
  several : bool;  (** it can be refused after it has written something *)
  run : Engine.session -> did;
}

type outcome = {
  did : (int * did) list;  (** by the place of the statement, the last first *)
  errors : (int * Answer.error) list;  (** the same of those that were refused *)
  again : int list;  (** those that had been done when the command first came *)
}

val into : Ask.t -> string -> into

val of_the_command : int list
(** The errors that end a command, and are not about one of its statements: the time is over, somebody ended it, or the database takes
    nothing. *)

val run : Ask.t -> ordered:bool -> statement list -> outcome

val as_one : Ask.t -> ?what:string -> into -> (Engine.session -> 'a) -> 'a
(** Something else that is written into it, all or nothing. What a duplicate or a document that is not valid is refused with
    says as much as for a statement.
    @param what kind of statement it is like *)

(** {1 Statements} *)

val insert : Ask.t -> into -> int -> Bson.t -> statement

type change = {
  selector : Bson.t;
  change : Bson.t;
  multi : bool;
  upsert : bool;
  sort : Bson.t;
  filters : Bson.t list;
  hint : Bson.t option;
  constants : Bson.t;
}

val update : Ask.t -> into -> said:Bson.t -> int -> change -> statement
(** @param said the statement as it came, for its [collation] *)

val delete : Ask.t -> into -> said:Bson.t -> int -> selector:Bson.t -> multi:bool -> hint:Bson.t option -> statement

val changes_of : string -> Bson.t option -> Bson.t
(** @raise Query.Refused.Refused for what is no change at all *)

val check_change : change -> unit
val before_that : (unit -> unit) -> statement -> statement
(** Something to check first, that this statement alone is refused for. *)

val if_meant : Ask.t -> string -> Bson.t -> statement -> statement
(** [if_meant ask collection said] has it refused by {!Meant.check}. *)

(** {1 Commands} *)

val shared : (string * Fields.kind) list
(** What all that write several documents have. *)

val is_ordered : Ask.t -> bool
val batch : Ask.t -> string -> Bson.t list
(** The statements in this field.
    @raise Query.Refused.Refused (16) if there are none or too many *)

val again : outcome -> (string * Bson.t) list
val insert_fields : (string * Fields.kind) list
val insert_all : Ask.t -> Answer.t
val update_fields : (string * Fields.kind) list
val update_all : Ask.t -> Answer.t
val delete_fields : (string * Fields.kind) list
val delete_all : Ask.t -> Answer.t
val check_find_and_modify : Bson.t -> unit
(** @raise Query.Refused.Refused for a command that says too much, or too little *)

val find_and_modify_fields : (string * Fields.kind) list
val find_and_modify : Ask.t -> Answer.t
