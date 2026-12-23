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

val remove_some : t -> string -> most:int -> int
(** Removes so many of these, and says how many there were. *)

val key : string -> int -> string
(** This and a number behind it, in six bytes that sort as the numbers do. *)

val to_number : string -> at:int -> int
(** The other way: the last six of a key. *)
