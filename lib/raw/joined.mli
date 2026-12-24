(** Documents with others in a field of theirs, as a [$lookup] makes them: the bytes of all of them are copied from where they lie, and nothing is read
    that is not needed for that.

    {[
      let joined = Joined.create () in
      match Joined.put joined "next" Each [ Found (first, [ last ]); Found (last, []) ] with
      | Rows raws -> List.map Raw.decode raws (* the first one with the last one in it, and nothing for the last *)
      | Odd _ -> []
    ]} *)

type t
(** The memory for what is made. *)

val create : unit -> t
val close : t -> unit

type how =
  | All  (** those that were found are an array in the field *)
  | Each  (** a document for each of them, with only this one in it, as an [$unwind] behind the [$lookup] makes them *)
  | Each_or_none  (** and if nothing was found, one without the field *)

type row =
  | Found of Raw.t * Raw.t list  (** a document, and what was found for it *)
  | Made of string list  (** or the bytes of what somebody else has made of one *)

type made =
  | Rows of Raw.t list  (** without keys, and good until the next ones are made or this is closed *)
  | Odd of int
      (** none, for the row with this number is damaged, or has the field more than once and is to be without it: somebody else has to make it *)

val put : t -> string -> how -> row list -> made
(** What these rows become with the found ones in the field with this name: where it is if it is there, and at the end if not. *)
