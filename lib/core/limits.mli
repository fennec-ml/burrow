(** How large a document may get. MongoDB keeps no larger one, and its drivers rely on that.

    {[
      let picture = Bson.doc [ ("data", Bson.str (String.make 20_000_000 'x')) ] in
      match Limits.check picture with () -> assert false | exception Refused.Refused (10334, _) -> ()
    ]} *)

val largest : int
(** 16 MB, as BSON has them. *)

val check : Bson.t -> unit
(** @raise Refused.Refused if it is larger (10334), or if there are more than 180 levels of documents and arrays in it (15) *)

val encode : Bson.t -> string
(** The same for one that is written: its bytes. *)
