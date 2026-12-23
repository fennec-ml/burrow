(** What a command is answered with.

    {[
      Answer.values [ ("n", Bson.int 3) ]
    ]} *)

type t = (string * Codec.part) list
(** Documents that are encoded already go into it as they are. It is without ["ok"], which all have. *)

val value : string -> Bson.t -> string * Codec.part
val values : (string * Bson.t) list -> t

(** {1 What it says} *)

val found : string -> t -> Bson.t option
(** What stands under this name, unless it is encoded already. *)

val number : string -> t -> int
(** 0 if there is none. *)

val is_refused : t -> bool

val returned : name:string -> t -> int option
(** How many documents or values the command with this name was answered with, if it is one that gives some. *)

val give_back : t -> unit
(** The memory of its documents, when nobody reads them any more; see {!Burrow.Gathered}. *)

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

val labelled : string list -> error -> error
(** With these [errorLabels], if there are any; see {!Labels}. *)

val refused : error -> t

val labels : string list -> t
(** For a command that was done and still has some. *)

val conflict : string -> 'a
(** 112: others were faster. *)

val now : unit -> Bson.t
val time : Burrow.Clock.time -> Bson.t
