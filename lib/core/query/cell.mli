(** The earth divided into squares: each {!Cube} face into four, each of those into four again, and so on 28 times, down to
    some centimetres. The plane of a [2d] index is one more such face.

    As the key of an index a cell is eight bytes, and all that lies in it has keys next to each other: a place is found by
    ranges of keys.

    {[
      let berlin = Query.Cell.of_point (Query.Globe.point 13.405 52.52) in
      let around = Query.Cell.above berlin 12 in (* about two kilometres wide *)
      Query.Cell.first around <= Query.Cell.point berlin && Query.Cell.point berlin < Query.Cell.behind around
    ]} *)

type t = {
  face : int;
  level : int;  (** 0 is the whole face *)
  x : int;  (** how many of its size are to the left of it, and below it *)
  y : int;
}
(** @canonical Burrow_core.Query.Cell.t *)

val deepest : int

val above : t -> int -> t
(** The one on a higher level, that is a smaller number, which this one is in. *)

val holds : t -> t -> bool
(** Whether the second one is a part of the first, or the same. *)

val parts : t -> t list
(** The four that it consists of, in the order of their keys. *)

(** {2 Where they are} *)

(** What is divided: from where on, both ways, and how wide a face of it is. *)
type frame = { on_plane : bool; from : float; width : float }
(** @canonical Burrow_core.Query.Cell.frame *)

val sphere : frame
(** The faces of the cube, from -1 to 1. *)

val plane : from:float -> until:float -> frame

val faces : frame -> t list
(** The largest cells. *)

val of_point : Globe.t -> t
(** The deepest one that it is in. *)

val on_plane : frame -> float -> float -> t

val over : frame -> int -> left:float -> low:float -> right:float -> high:float -> t list
(** Cells that cover a part of a face, up to four, all of one size and as small as that can be. *)

val half : frame -> t -> float
(** Of its width. *)

val middle : frame -> t -> float * float

val along : frame -> float -> int -> float
(** One of these two, without the pair: from {!half} and the [x] or [y] of a cell. *)

(** {2 Keys} *)

val size : int

val point : t -> string
(** The key of a point in a cell of the deepest level. *)

val first : t -> string
(** The least key of a point in it. *)

val compare : t -> t -> int
(** By {!first}. *)

val behind : t -> string
(** The next after all of them. *)

val area : t -> inside:bool -> string
(** The key of something that is not a point, of which this cell has a part, or that has all of the cell [inside]. *)

val is_area : string -> bool
(** Whether a key is one of these, and not a point. *)

val first_area : t -> string
(** The least key of such a cell in this one, itself among them; the next after all of them is {!behind_area}. *)

val behind_area : t -> string
