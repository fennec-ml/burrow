(** For who does the writes of {!Backend.S.write}. *)

val check : Backend.write -> unit
(** Refuses (9) an [Update] with a whole document, by which all its other fields would be lost, and a [Replace] with operators. *)

val nothing : Backend.written
(** All of it zero. *)

val in_parts : ordered:bool -> (Backend.write list -> Backend.written * int * Backend.write list) -> Backend.write list -> Backend.written
(** Goes on until a function has done them all: it does some, and gives what came of them, how many they were, and the others. *)

val one_by_one : ordered:bool -> (Backend.write -> Backend.written) -> Backend.write list -> Backend.written
(** The same with one that raises for what is refused. *)

val settle : ordered:bool -> Backend.written -> Backend.written
(** Raises the first refusal, if they are [ordered]. *)
