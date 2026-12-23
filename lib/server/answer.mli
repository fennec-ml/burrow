(** What a command is answered with.

    {[
      Answer.values [ ("n", Bson.int 3) ]
    ]} *)

type t = (string * Codec.part) list
(** Documents that are encoded already go into it as they are. It is without ["ok"], which all have. *)

val value : string -> Bson.t -> string * Codec.part
val values : (string * Bson.t) list -> t

(** {1 Errors} *)

type error = { code : int; why : string; more : (string * Bson.t) list  (** as [keyPattern] and [keyValue] of a duplicate *) }

exception Failed of error
(** For one that has more to say than {!Query.Refused.Refused}. *)

val error : exn -> error option
(** What MongoDB calls it, if it is a refusal and not a mistake in here. *)

val fields : error -> (string * Bson.t) list
(** For one statement among several. *)

val has_errors : t -> bool
(** Whether a statement was refused in a command that is answered all the same. *)

val refused : ?labels:string list -> error -> t

val transient : string
(** The label of an error in a transaction which may succeed if all of it is done again. Drivers do that by themselves. *)

val passes : error -> bool
(** Whether it has that label. *)

val conflict : string -> 'a
(** 112: others were faster. *)

val now : unit -> Bson.t
