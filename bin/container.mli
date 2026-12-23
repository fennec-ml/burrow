(** [burrow container], with which an image begins: it does with the environment and the volumes what the image [mongo] does.

    - [MONGO_INITDB_ROOT_USERNAME] and [MONGO_INITDB_ROOT_PASSWORD], or files that are named by the same with [_FILE]: the first user;
      everybody has to log in.
    - [/docker-entrypoint-initdb.d]: scripts for the first start, which begin in the database [MONGO_INITDB_DATABASE].
    - It listens on all addresses if it is not told where to.
    - The data belongs to an ordinary user, and the server runs as this one, also if the container is begun as root. *)

exception Wrong of string

type asked = Serve of string list  (** with these options *) | Ping of string list | Program of string * string list  (** another one *)

val asked : string list -> asked

val prepare : Settings.t -> Settings.t * First_start.t
(** @raise Wrong *)

val step_down : Settings.t -> unit
(** From root to the ordinary user, who gets the data. *)

val execute : string -> string list -> int
(** In the place of this process. It returns only if there is no such program. *)
