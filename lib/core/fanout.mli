(** Tells subscribers of events, one after another and in the order in which they happened, and never while a lock is held: a
    subscriber may write to what it hears from, and one that waits for something holds up only the other subscribers.

    {[
      let fan = Fanout.create () in
      let _ = Fanout.subscribe fan ~ready:true print_endline in
      (* whoever has data and a lock says what happened while it holds the lock, and tells of it after that *)
      Mutex.protect lock (fun () -> change (); Fanout.enqueue fan "changed");
      Fanout.pump fan
    ]} *)

type 'e t
type 'e sub

val create : unit -> 'e t

val subscribe : 'e t -> ready:bool -> ('e -> unit) -> 'e sub
(** One that is not [ready] has its events kept for it. That is for who first has to read how things are: subscribe, read, and
    then say {!ready}. It then hears of everything since, and perhaps again of what it has read already. *)

val ready : 'e t -> 'e sub -> unit

val unsubscribe : 'e t -> 'e sub -> unit
(** An event that is on its way in another fiber may still come. *)

val count : 'e t -> int

val enqueue : 'e t -> 'e -> unit
(** Tells nobody yet, so it can be called under any lock. *)

val pump : 'e t -> unit
(** Tells of all that is enqueued, or leaves it to the fiber that is doing so already. A subscriber that raises is passed over. *)

val publish : 'e t -> 'e -> unit
(** {!enqueue} and {!pump}. *)

val on_drained : 'e t -> (unit -> unit) -> unit
(** Runs this when all that is enqueued up to now has been told, which can be at once. *)
