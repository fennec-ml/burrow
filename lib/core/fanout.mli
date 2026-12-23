(** Tells subscribers of events, one after another and in the order in which they happened, and never while a lock is held: a
    subscriber may write to what it hears from, and one that waits for something holds up only the other subscribers.

    {[
      let fan = Fanout.create () in
      let _ = Fanout.subscribe fan print_endline in
      (* whoever has data and a lock says what happened while it holds the lock, and tells of it after that *)
      Mutex.protect lock (fun () -> change (); Fanout.enqueue fan "changed");
      Fanout.pump fan
    ]} *)

type 'e t
type 'e sub

val create : unit -> 'e t

val subscribe : 'e t -> ('e -> unit) -> 'e sub
(** To what is enqueued from now on. *)

val unsubscribe : 'e t -> 'e sub -> unit
(** An event that is on its way in another fiber may still come. *)

val count : 'e t -> int

val waiting : 'e t -> int
(** How many times something was enqueued that nobody was told of yet. *)

val is_quiet : 'e t -> bool
(** Whether all that is enqueued has been told. *)

val enqueue : 'e t -> 'e -> unit
(** Tells nobody yet, so it can be called under any lock. *)

val enqueue_all : 'e t -> 'e Seq.t -> unit
(** Many events, which need not be there yet: one is made when all have been told of the one before it. They are read once, up to
    where that raises. *)

val enqueue_or : 'e t -> most:int -> instead:'e -> 'e -> unit
(** The same, unless a subscriber holds up the others and so many events wait already: then all of them are forgotten, and only
    [instead] is told. *)

val pump : 'e t -> unit
(** Tells of all that is enqueued, or leaves it to the fiber that is doing so already. A subscriber that raises is passed over. *)

val publish : 'e t -> 'e -> unit
(** {!enqueue} and {!pump}. *)

val on_drained : 'e t -> (unit -> unit) -> unit
(** Runs this when all that is enqueued up to now has been told, which can be at once. *)
