(** What a process may use of the machine if it is in a container: Linux has groups of processes for that, and what is said of each group around this one holds,
    too. [None] is no limit.

    {[
      match Control_group.memory () with Some bytes -> Printf.printf "%d bytes" bytes | None -> print_endline "all there is"
    ]} *)

val memory : ?read:(string -> string option) -> unit -> int option
(** Bytes.
    @param read what is in a file, if there is one: a test can have others *)

val processors : ?read:(string -> string option) -> unit -> float option
(** As much time as so many have, 1.5 of them for example. *)
