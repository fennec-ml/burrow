(** What is done with a directory in which there are no databases yet, before others can reach them: the first user, and scripts. It is
    what the image [mongo] does.

    Meanwhile there is a server that listens on 127.0.0.1 only and lets everybody in. *)

type t = {
  root : (string * string) option;  (** the name and the password of a user with the role [root] *)
  scripts : string list;  (** files that end with [.js], for mongosh, or [.sh] *)
  database : string;  (** that the former begin in *)
}

exception Failed of int * string
(** How a script ended, or 1, and what went wrong. *)

val run : t -> Log.t -> Settings.t -> Burrow.Databases.t -> directory:string -> net:_ Eio.Net.t -> unit
(** Does nothing if there are databases already. What was left behind by one that did not come to its end is removed, and all is
    done again: nobody else has written to it.
    @raise Failed *)
