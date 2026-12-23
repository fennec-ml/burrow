(** What [$changeStream] asks for.

    {[
      Change_options.read ~db:"shop" ~collection:(Some "orders") (Bson.doc [ ("fullDocument", Bson.str "updateLookup") ])
      (* { scope = Collection ("shop", "orders"); events = { full = Looked_up; ... }; beginning = Now } *)
    ]} *)

(** All databases, one, or a collection in one. None of them need be there. *)
type scope = Everything | Database of string | Collection of string * string

type beginning =
  | Now
  | At of Burrow.Clock.time  (** with all that has this time or a later one, which can be yet to come *)
  | Behind of Resume_token.t

type t = { scope : scope; events : Change_event.options; beginning : beginning }

val internal : string list
(** The databases that nobody can watch. *)

val read : db:string -> collection:string option -> Bson.t -> t
(** @param db where it is asked
    @raise Query.Refused.Refused *)
