(** How large a document may get. MongoDB keeps no larger one, and its drivers rely on that.

    {[
      let picture = Bson.doc [ ("data", Bson.str (String.make 20_000_000 'x')) ] in
      match Limits.check Insert picture with () -> assert false | exception Query.Refused.Refused (10334, _) -> ()
    ]} *)

type way = Insert | Update | Upsert  (** how it comes to be there, for what is said about one that is too large *)

val largest : int
(** 16 MB, as BSON has them. *)

val check_asked : Bson.t -> unit
(** A selector, a projection or a pipeline can have as many levels of documents and arrays as fit into a message.
    @raise Refused.Refused if there are more than 200 in it (15) *)

val check : way -> Bson.t -> unit
(** @raise Refused.Refused if it is larger (10334), if there are more than 180 levels of documents and arrays in it (15), or if a zero byte is in the
    name of a field (9867600) or in a regular expression (51109) *)

val check_size : way -> string -> unit
(** Of one that is encoded.
    @raise Refused.Refused if it is larger (10334) *)

val encode : way -> Bson.t -> string
(** The same for one that is written: its bytes. *)

val encode_made : Bson.t -> string
(** The bytes of one that is not kept, but was made by a stage or a projection. That can have 16 KB and 20 levels more. *)

val check_made : int -> unit
(** The same for one that has so many bytes already. *)
