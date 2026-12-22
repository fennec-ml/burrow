(** The commands there are, and what each may be used for. *)

(** What every connection of an endpoint shares. *)
type server = { databases : Burrow.Databases.t; cursors : Cursors.t; read_only : bool; max_message_bytes : int }

(** Who asks. Without logins there is no user, who may do everything. *)
type who = { user : string option; roles : Role.t list; peer : string; connection : int }

exception Denied

type reply = (string * Codec.part) list

val values : (string * Bson.t) list -> reply

val run : server -> who -> Bson.t -> reply
(** The answer to a command, without ["ok"].
    @raise Denied if the roles do not allow it
    @raise Query.Refused.Refused and what the engine raises *)

val why : exn -> (int * string) option
(** MongoDB's code for what was refused, and the reason. *)
