(** How the server is to be, from its command line and its configuration file. *)

type tls = {
  certificate : string;  (** a file with the key too *)
  authorities : string option;  (** a file with those who sign the certificates of clients *)
  any_certificate : bool;  (** also if nobody has signed it *)
  no_certificate : bool;
  plain_too : bool;
  versions : [ `TLS_1_2 | `TLS_1_3 ] list;
}

type log = { file : string option; append : bool; reopen : bool  (** when it is rotated *); utc : bool }

type t = {
  directory : string option;  (** none if everything is kept in memory *)
  port : int;
  hosts : string list;
  socket : (string * int) option;  (** the directory and the permissions of the one in the file system *)
  most_connections : int;
  tls : tls option;
  login_needed : bool;
  javascript : bool;
  key_file : string option;
  replica_set : string option;
  changes : Burrow.Oplog.reach option;  (** how far the log goes back that they are kept in, if somebody chose that *)
  slow_ms : int;
  profiling : Burrow_server.profiling;
  parameters : (string * string) list;
  test_commands : bool;  (** clients may make commands fail *)
  log : log;
  fork : bool;
  pid_file : string option;
  time_zones : string option;
  given : Bson.t;  (** all of it, as [getCmdLineOpts] shows it *)
  without_effect : (string * string) list;  (** options that make no difference here, and why *)
}

exception Refused of int * string
(** What cannot be, with MongoDB's number for it. *)

val usual_log : log

val everywhere : string list
(** The hosts of [--bind_ip_all]. *)

val is_given : t -> string -> bool
(** Whether somebody chose this option, by its key, as in [is_given settings "net.bindIp"]. *)

val of_command_line : Command_line.t -> t
(** Reads the file that it names.
    @raise Refused
    @raise Options.Wrong *)
