(** A change stream: the events of some collections, made from the logs of their databases when somebody asks for them.

    {[
      let asked = Change_options.read ~db:"shop" ~collection:(Some "orders") spec in
      let changes = Changes.open_ databases asked (Change_stages.compile stages) in
      Changes.next changes ~docs:100
    ]}

    Between two questions it is a place in each log and nothing else, so one that nobody reads costs nothing, and one that is slow
    holds up no one. *)

type t

val open_ : Burrow.Databases.t -> Change_options.t -> Change_stages.t -> t
(** What does not say where to begin does so now. A database that has no log keeps one from now on. *)

val next : t -> ?pace:(unit -> unit) -> docs:int -> unit -> string list
(** Up to so many events that are there, encoded, and no more than a reply can hold.
    @raise Query.Refused.Refused
      (286) if its log no longer goes back to where it should go on, (280) if something came after an event which is not there, and (136)
      if it has been slower than its log *)

val await : t -> seconds:float -> (unit -> 'a option) -> 'a option
(** Looks, and again whenever there may be more, until there is something or so much time has passed. *)

val token : t -> Bson.t
(** Where to go on after what was given: behind the last event, or behind all that it has looked at since. *)

val at_end : t -> bool
(** What it was about is gone, and it has said so. *)
