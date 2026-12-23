(** What an index lies in: {!Query.Text_index.table}. *)

type t = Query.Text_index.table = {
  find : string -> string option;
  from : string -> (string * string) Seq.t;
  put : string -> string -> unit;
  remove : string -> unit;
}

val in_memory : Query.Text_index.memory
(** An empty one. *)

val starting : t -> string -> (string * string) Seq.t
(** The entries whose keys begin with this. *)

val clear : t -> string -> unit
(** Removes these. *)

val number : int -> string
(** Four bytes that sort as the numbers do. *)
