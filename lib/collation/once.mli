(** Something that is made when it is first asked for, as [lazy] does it, but by several domains if need be.
    {[ let table = Once.make (fun () -> unpack ()) in Once.get table ]} *)

type 'a t

val make : (unit -> 'a) -> 'a t
val get : 'a t -> 'a
