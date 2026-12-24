(** Documents with which several calculate. To look for a field in a document takes about as long as to look for all fields that anybody wants of it. So each
    is gone through once, and everybody gets their own fields of it. *)

type t

val for_ : Query.Calculation.t list -> t * Source.t list
(** What each of these asks for, for {!Calculate.read}. A source has all that was given last, and gives it once. To be closed behind all of them. *)

val give : ?passing:bool -> t -> Raw.t list -> (unit -> unit) -> unit
(** The next documents, and each time that some of them are there it is called to have them read.
    @param passing they are gone when the next ones come *)

val close : t -> unit
