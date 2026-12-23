(** Reading places as MongoDB does: a pair of numbers, longitude and latitude, as an array or as the first two fields of a
    document; or GeoJSON.

    {[
      Geojson.read Bson.(doc [ ("type", str "Point"); ("coordinates", array [ float 13.4; float 52.5 ]) ]) = At (13.4, 52.5)
    ]} *)

type t =
  | At of float * float  (** a point, as it is written: a pair need not be on the earth, but GeoJSON's is *)
  | Figures of Area.figure list  (** everything else, and more than one if it has several parts *)

exception No_place of string
(** Why it is none: MongoDB's words, or most of them. *)

val read : ?asked:bool -> Bson.t -> t
(** [asked]: it is in a question, not in a document. There a polygon may say with its coordinate system that it is to the left of its
    border, even if that is most of the earth, and a pair is on the earth and has nothing behind it. *)

val pair : ?alone:bool -> Bson.t -> float * float
(** [alone]: with nothing behind it. *)

val point : Bson.t -> float * float
(** That of a GeoJSON point. *)
