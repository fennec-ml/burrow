(** An operation as it is told of when it is done: what it was, what it had to read for that, and how long it took.

    {[
      List.map (Performed.document ask) (Performed.of_command ask (Ok answer) ~seconds)
      (* [{ op: "query", ns: "shop.orders", command: { find: "orders", … }, keysExamined: 3, docsExamined: 3, nreturned: 3, … }] *)
    ]} *)

type t = {
  op : string;  (** what MongoDB calls it: ["query"], ["update"], … *)
  db : string;
  ns : string;
  command : Bson.t;  (** or the one statement of it *)
  origin : Bson.t option;  (** what began the cursor of a [getMore] *)
  seconds : float;
  stages : Stages.t option;  (** how it found what it is about, if it had to look for something *)
  keys : int;
  documents : int;  (** how many entries of indexes and documents were read *)
  returned : int option;
  counted : (string * Bson.t) list;  (** what is counted, under MongoDB's names *)
  length : int option;  (** of the answer *)
  failed : Answer.error option;
}

val whole : Ask.t -> (Answer.t, Answer.error) result -> seconds:float -> t

val of_command : Ask.t -> (Answer.t, Answer.error) result -> seconds:float -> t list
(** One, or one for each statement of an [update], a [delete] and a [bulkWrite] if those were looked at by themselves, see {!Seen.start}. *)

val is_recorded : string -> bool
(** Whether MongoDB's profiler knows of commands with this name. It does not record a [ping], for one. *)

val document : Ask.t -> t -> Bson.t
(** As [system.profile] has it. *)
