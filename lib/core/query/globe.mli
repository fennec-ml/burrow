(** Points on the earth, as arrows of length one from its middle: without borders or poles, and with little trigonometry.

    {[
      let berlin = Query.Globe.point 13.405 52.52 and paris = Query.Globe.point 2.3522 48.8566 in
      Query.Globe.earth *. Query.Globe.angle berlin paris (* metres *)
    ]} *)

type t = { x : float; y : float; z : float }

val earth : float
(** Its radius in metres, as MongoDB has it. *)

val is_on : float -> float -> bool
(** Whether there is such a longitude and latitude. *)

val point : float -> float -> t
(** From longitude and latitude in degrees. *)

val same : t -> t -> bool
val dot : t -> t -> float
val cross : t -> t -> t

val products : float -> float -> float -> float -> float
(** [products a b c d]: a * b + c * d, rounded alike on every machine. *)

val plus : t -> t -> t
val minus : t -> t -> t
val times : float -> t -> t

val unit : t -> t
(** Of length one, unless it has none. *)

(** {2 Distances} *)

val angle : t -> t -> float
(** In radians. *)

val chord : t -> t -> float
(** Straight through the earth, and squared: it orders points as {!angle} does, and costs next to nothing. *)

val chord_of : float -> float
(** That of an angle. *)

(** {2 Circles that have all of something} *)

type circle = { middle : t; cosine : float  (** of the angle from the middle to the border *) }

val everywhere : circle

val around : t array -> circle
(** Some points, and the ways between them. It is {!everywhere} if they are not well within one half of the earth. *)

val is_in : circle -> t -> bool

val are_apart : circle -> circle -> bool
(** Nothing is in both, nor nearer to something in the other than about a centimetre. *)

(** {2 Arcs} *)

val across : t -> t -> t
(** To the left of the arc from one to the other; not of length one. *)

val to_arc : t -> t -> t -> float
(** [to_arc p a b]: the angle from [p] to the nearest point of the shortest arc between the two. *)
