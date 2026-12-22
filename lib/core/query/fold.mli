(** What [$sum], [$push] and the others gather, one value at a time. *)

val missing : Bson.t
(** Stands for the absence of a value. Compare with [==]. *)

module Table : Hashtbl.S with type key = Bson.t

type t = { add : Bson.t -> unit; result : unit -> Bson.t }

val sum : unit -> t
val average : unit -> t
val min : unit -> t
val max : unit -> t
val deviation : sample:bool -> unit -> t
val first : unit -> t
val last : unit -> t
val count : unit -> t
val push : unit -> t
val add_to_set : unit -> t
val merge : unit -> t
val first_n : int -> unit -> t
val last_n : int -> unit -> t
val min_n : int -> unit -> t
val max_n : int -> unit -> t

val percentiles : float list -> (Bson.t list -> Bson.t) -> unit -> t
(** The result is made from the value at each percentile. *)
