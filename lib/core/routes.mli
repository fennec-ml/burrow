(** Which of many queries a document can concern, found without asking each of them. One that wants a field to have a value is
    kept in a table under that value: a message finds the live queries of its own room, however many rooms there are.

    {[
      let routes = Routes.create () in
      List.iter (fun room -> ignore (Routes.add routes (selector [ ("room", room) ]) room)) rooms;
      Routes.find routes [ message ] tell_the_room
    ]} *)

type 'a t

type 'a route
(** Where one of them is kept. *)

val create : unit -> 'a t

val add : 'a t -> Query.Matcher.t -> 'a -> 'a route
(** Under a value that few others ask for, or that is one of a list. If the selector asks for no value, as a range does not, every
    document finds it. *)

val remove : 'a t -> 'a route -> unit

val find : 'a t -> Bson.t list -> ('a -> unit) -> unit
(** All whose selector one of these documents can match. Some come that do not match, and one can come more than once. *)

val iter : ('a -> unit) -> 'a t -> unit
(** All that there are, and one can come more than once here, too. *)

val is_empty : 'a t -> bool
