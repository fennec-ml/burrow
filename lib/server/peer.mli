(** Who is at the other end of a connection. *)

type doing = { running : Running.t; db : string; command : Bson.t; mutable session : string option }

type t = private {
  number : int;
  address : string;
  local : bool;  (** it comes from this machine *)
  reached : string Lazy.t;  (** the address of ours that it is connected to *)
  hear : Event.t -> unit;
  stop : exn -> unit;  (** ends the connection *)
  mutable account : Account.t option;  (** once it has logged in *)
  mutable owner : string;  (** see {!Session.owner} *)
  mutable program : Bson.t option;  (** what it says of itself *)
  mutable doing : doing option;
  mutable sent : (float * int) option;  (** an answer that is on its way: since when, and its bytes *)
}

val make : local:bool -> reached:string Lazy.t -> hear:(Event.t -> unit) -> stop:(exn -> unit) -> string -> t
(** By its address. *)

val is : t -> Account.t option -> unit
(** It has logged in, or out. *)

val says : t -> Bson.t -> unit
(** What program it is, which it can say once. *)

val does : t -> doing option -> unit
val is_sent : t -> int option -> unit

exception Too_slow

val must_go_on : t -> unit
(** Stops a connection that does not take its answer: who asks for much and reads nothing would fill the memory. *)

val tell : t -> ?user:string -> Event.what -> unit
(** The one who opened the endpoint.
    @param user who it says it is, if it has not logged in *)

val ever : unit -> int
(** How many there have been. *)
