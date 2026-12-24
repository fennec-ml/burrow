(** What is made when somebody asks for it first, for what several domains share: something lazy refuses those that ask while another one still makes it.
    Here each of these makes it for itself.

    {[
      let primes = Once.make (fun () -> search 1000) in
      Once.get primes
    ]} *)

type 'a t

val make : (unit -> 'a) -> 'a t
val get : 'a t -> 'a
