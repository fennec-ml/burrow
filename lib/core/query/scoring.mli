(** [$score]: gives each document a score, which lies beside it from then on, see {!Scored}.

    {[
      let score = Query.Scoring.read (Bson.doc [ ("score", Bson.str "$stars"); ("normalization", Bson.str "minMaxScaler") ]) in
      Flow.run (Query.Scoring.flow score) cafes
      (* the one with the most stars has 1.0, and the one with the fewest 0.0 *)
    ]} *)

type t

val read : ?vars:Vars.t -> ?late:bool -> Bson.t -> t
(** For [late] see {!Expr.compile}.
    @raise Refused.Refused *)

val flow : t -> Flow.stage

val is_of_each : t -> bool
(** Whether a document has its score whatever the others have. *)

val each : t -> Bson.t -> Bson.t
(** The document with it, if so. *)

(** {2 What a score is made of} *)

val number : Bson.t -> float
(** What was computed as one.
    @raise Refused.Refused if that is no number *)

val sigmoid : float -> float

val scaled : float list -> float -> float
(** Where a number lies between the least of these and the greatest, as one from 0 to 1. *)

val kinds : string list
(** The ways to bring scores of several kinds into one order, by the names that [normalization] has for them. *)

val written : Bson.t -> string
(** An expression, as the details of a score have it. *)
