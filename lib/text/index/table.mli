(** What an index lies in: a table of strings in the order of their bytes. One on disk has it from the transaction that it is asked in, one in memory from a
    map. *)

type t = {
  find : string -> string option;
  from : string -> (string * string) Seq.t;  (** the entries from this key on *)
  put : string -> string -> unit;
  remove : string -> unit;
}

val starting : t -> string -> (string * string) Seq.t
(** The entries whose keys begin with this. *)

val clear : t -> string -> unit
(** Removes these. *)

val number : int -> string
(** Four bytes that sort as the numbers do. *)
