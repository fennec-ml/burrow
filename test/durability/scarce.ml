(* Memory that runs out: what the C of the database asks for, and not what OCaml does. *)

external after : int -> bool -> unit = "scarce_after" [@@noalloc]
(** So many times there still is some, and then once there is none; with [true] there is none from then on. *)

external enough : unit -> int = "scarce_enough" [@@noalloc]
(** From now on there is always some. How often there was none. *)
