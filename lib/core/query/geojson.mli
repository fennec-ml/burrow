(** Reading places as MongoDB does: a pair of numbers, longitude and latitude, as an array or as the first two fields of a
    document; or GeoJSON.

    {[
      Query.Geojson.read Bson.(doc [ ("type", str "Point"); ("coordinates", array [ float 13.4; float 52.5 ]) ]) = At (13.4, 52.5)
    ]} *)

type t =
  | At of float * float  (** a point, as it is written: a pair need not be on the earth, but GeoJSON's is *)
  | Figures of Area.figure list  (** everything else, and more than one if it has several parts *)
(** @canonical Burrow_core.Query.Geojson.t *)

exception No_place of string
(** Why it is none: MongoDB's words, or most of them. *)

val read : ?asked:bool -> ?name:string -> Bson.t -> t
(** What is in a document can still have a {!flaw}. [asked]: it is in a question, and has none. There a polygon may say with its
    coordinate system that it is to the left of its border, even if that is most of the earth, and a pair is on the earth and has
    nothing behind it. *)

val flaw : t -> string option
(** What is wrong with the border of a polygon, if anything is: see {!Flaw}. Then it is no place. To know it takes longer than to
    know what is far away, so it is asked last. *)

val pair : ?alone:bool -> Bson.t -> float * float
(** [alone]: with nothing behind it. *)

val point : Bson.t -> float * float
(** That of a GeoJSON point. *)
