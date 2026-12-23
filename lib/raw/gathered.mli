(** The documents of an answer as one array of BSON, in memory that is not OCaml's: nothing is made for each of them on the way from the map of the file
    to who sends them.

    {[
      let all = Gathered.create () in
      let n = Gathered.put all found ~most:100 ~bytes:max_int in
      send (Gathered.array all);
      Gathered.give_back (Gathered.array all)
    ]} *)

type t

val create : unit -> t

val put : t -> Raw.t list -> most:int -> bytes:int -> int
(** Copies the first ones, no more than so many, and says how many. That can be fewer, and is none only if all that it has would be more than so many
    [bytes] with the next one. The first of all has always room. *)

val pick : t -> Query.Projection.copied -> Raw.t list -> encode:(Raw.t -> string) -> most:int -> bytes:int -> int
(** The same with only some of their fields. C has done it when the others wait for it no longer than usual: a document that takes longer is what [encode]
    makes of it. *)

val put_text : t -> string -> bytes:int -> bool
(** The same for one that is encoded already. *)

val array : t -> Codec.apart
(** What it has. Nothing can be put into it after that. *)

val copy : Codec.memory -> Bytes.t -> int -> int -> unit
(** So many of its bytes, the last number, to that place. Nobody looks whether they are there. *)

val drop : t -> unit
(** For one that is not needed after all. *)

val give_back : Codec.apart -> unit
(** The memory, once nobody reads it any more. What is forgotten is taken back by the collector, which does not know how much it is. *)
