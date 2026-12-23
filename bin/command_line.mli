(** What stands on the command line.

    {[
      Command_line.parse [ "--dbpath"; "/data"; "--port=27018"; "-vv" ]
    ]} *)

type action = Run | End_server  (** the one that has this directory *) | Show_help | Show_version

type t = {
  action : action;
  config : string option;  (** a file with more *)
  given : (string * Bson.t) list;  (** by the keys that {!Options} have *)
}

exception Invalid_command of string
(** A word that belongs to no option. *)

val parse : string list -> t
(** @raise Options.Wrong *)
