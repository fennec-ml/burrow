(** The bytes of a connection, a message at a time.

    {[
      let wire = Wire.over flow in
      let message = Wire.message wire ~largest:48_000_000 in
      ...
      Wire.send wire answer ~length
    ]}

    A socket is read and written here itself. A flow of Eio asks the system before each reading and writing what else is ready, and
    tries to read before there is anything: with small commands that would be most of the work, and the more the more clients there are. *)

type t

val over : _ Eio.Flow.two_way -> t
(** A socket has to be used by nothing else from here on. *)

val message : t -> largest:int -> string
(** The next message, whole.
    @raise Frame.Malformed if it says that it is larger
    @raise End_of_file if the other side is gone *)

val wait : t -> unit
(** Until there is something to read, which stays there for {!message}.
    @raise End_of_file if there will be nothing any more *)

val send : t -> bytes -> length:int -> unit
(** The first so many of these bytes.
    @raise End_of_file if the other side is gone *)
