(** The bytes of a connection, a message at a time.

    {[
      let wire = Wire.over arrivals flow in
      let message = Wire.message wire ~largest:48_000_000 in
      Wire.send wire (fst (Frame.reply (Frame.parse message) answer))
    ]}

    A socket is read and written here itself. A flow of Eio asks the system before each reading and writing what else is ready, and
    tries to read before there is anything: with small commands that would be most of the work, and the more the more clients there are. *)

type t

val over : Arrivals.t -> _ Eio.Flow.two_way -> t
(** A socket has to be used by nothing else from here on. *)

val beneath_tls : Arrivals.t -> [> Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t -> [ Eio.Flow.two_way_ty | Eio.Resource.close_ty ] Eio.Resource.t
(** What {!Tls_eio} is to read and write, so that those who say nothing cost nothing here either. *)

val message : t -> largest:int -> string
(** The next message, whole.
    @raise Frame.Malformed if it says that it is larger
    @raise End_of_file if the other side is gone *)

val wait : t -> unit
(** Until there is something to read, which stays there for {!message}.
    @raise End_of_file if there will be nothing any more *)

val send : t -> Frame.piece list -> unit
(** One behind the other.
    @raise End_of_file if the other side is gone *)
