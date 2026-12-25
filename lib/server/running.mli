(** A command that is being answered: since when, and what can end it before it is done.

    {[
      let running = Running.start () in
      Running.limit running 0.1;
      Engine.count db ~pace:(fun () -> Running.step running) people selector
    ]}

    One fiber after another runs in a domain, and the program whose database it is has its own there. So a long command makes
    room every two milliseconds, which is also when it finds out that it should end. *)

type t

val start : ?takes_long:(t -> unit) -> ?memory:int -> unit -> t
(** @param takes_long is called once if it does not end within its first turn
    @param memory the bytes that this process may grow by in its turns, before it is ended (146) *)

val work : t -> (unit -> 'a) -> 'a
(** Does what the command is about. When that is done or has failed it can only be told and answered, and nothing ends it any more. *)

val limit : t -> float -> unit
(** So many seconds it may take, from its start on. *)

val id : t -> int
val since : t -> float

val worked : t -> float
(** For how many seconds, without those of {!waiting}. *)

val deadline : t -> float
(** [infinity] without one. *)

val grown : t -> int
(** The bytes that its turns have added to OCaml's heap, more or less. *)

(** {1 All of them} *)

val begun : unit -> int
(** A number that is another one after each {!start}. *)

val is_one_at_work : unit -> bool
(** Whether any does something, and does not only wait for something to happen. *)

(** {1 While it is answered} *)

val step : t -> unit
(** To be called for every document or as often. Costs next to nothing most of the time.
    @raise Query.Refused.Refused if the command is to end: 50 if its time is over, or what {!end_} was given *)

val look : t -> unit
(** {!step}, for what took longer: a part of a document's work, see {!Burrow.Turns}. *)

val check : t -> unit
(** The same without making room. *)

val also : t -> (unit -> unit) -> unit
(** To be called by {!step} too, a few thousand times a second. *)

val end_ : t -> int -> string -> unit
(** The command ends at its next step with this error, or as soon as it begins. *)

val in_turn : t -> ((unit -> unit) -> 'a) -> 'a
(** For what has to wait before it can begin: the function is given another one, to call when its turn has come. If the time
    is over before, it never begins. *)

val waiting : t -> (unit -> 'a) -> 'a
(** For what waits for something to happen, and is not to go on waiting when the command is to end. *)
