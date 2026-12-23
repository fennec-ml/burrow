(** What takes long lets others go on, and can be ended. A loop that can have millions of turns, such as one over the elements of an
    array that an expression made, calls {!now} every few hundred of them.

    {[
      List.iteri (fun i v -> Pace.at i; add v) elements
    ]}

    That does nothing unless somebody who answers many at once wants to know, as a server does. *)

val now : unit -> unit
(** Raises whatever is to end the work that this is a part of. *)

val at : int -> unit
(** {!now}, once in so many {!turns} of a loop. *)

val turns : int ref
(** How many that are, which is a power of two. A turn can compare two numbers or go through a million, and who measures how long it is from
    one {!now} to the next can have more of them. *)

val step : unit -> unit
(** The same, for so many calls: where a function calls itself for what is inside, as with the arrays in an array, and so has no turns
    to count. A value can have another one in it twice, which has another one in it twice: it is small, and goes on for ever. *)

val after : int -> unit
(** {!now}, if this much was gone through in one piece: so many elements, or eight times as many bytes. *)

val sort : ('a -> 'a -> int) -> 'a list -> 'a list
(** [List.stable_sort] *)

val make_room : (unit -> unit) ref
(** What {!now} does. *)
