(** The options of [mongod], and what Burrow makes of each.

    One can stand on the command line, as [--dbpath /data], or in a configuration file, as [storage.dbPath: /data]. In here it
    goes by the second. *)

type kind =
  | Flag
  | Whole
  | Octal
  | Number
  | Text of string  (** and what {!help} calls it: [DIR] or [FILE] *)
  | Mode  (** of the profiler, which is a number on the command line and a word in a file *)

type use =
  | Used
  | Idle of string  (** it is taken and does nothing, for this reason *)
  | Refused of string  (** without it the server would not be what was asked for *)

type t = { key : string; names : string list  (** on the command line *); kind : kind; use : use; help : string }

val all : t list
val by_name : string -> t option

val by_key : string -> t option
(** Also by one that starts with [net.ssl], as [net.tls] was called before. *)

val short_for : string -> (string * Bson.t) option
(** Names on the command line that say what a key is to be: [auth] is [security.authorization: enabled]. *)

exception Wrong of string

val wrong : ('a, unit, string, 'b) format4 -> 'a
(** @raise Wrong *)

val value : t -> shown:string -> string -> Bson.t
(** What a text stands for as the value of this option.
    @param shown what it is called where it was given
    @raise Wrong *)

val about_mongod : string
(** Why some of them make no difference. *)

val help : string

val line : string * string -> string
(** One line of it: how something is written, and in a second column what it does. *)
