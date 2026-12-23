(** A part of an index before it is written: all that some documents have there, sorted. Making it is most of the work of an index, and needs nothing of it.
    {[
      let draft = Draft.make fields mails in
      (* in a transaction that others wait for *)
      let writer = Segment.writer table ~id ~at:0 in
      Draft.write draft writer;
      ignore (Segment.pause writer)
    ]} *)

type document = Query.Text_index.document = {
  id : string;
  prefix : string;  (** which each of its words begins with here *)
  value : Bson.t;
  size : int;  (** of its texts in bytes *)
}

type t

val make : ?pause:(unit -> unit) -> Fields.t -> document list -> t
(** @param pause is called about every millisecond
    @raise Query.Refused.Refused for a language that there is not *)

val documents : t -> (string * Score.string_ array) list
(** Their ids and strings, in the order of their numbers from zero on. One without any words is not among them. *)

val languages : t -> Language.t list
(** The ones that some of them are in. *)

val write : t -> Segment.writer -> unit
(** All the words, with the documents that have them. *)
