(** What is known of many documents, by their numbers. Between those of two documents there can be very many that no document has any more, since one that
    changes gets a new one: so there is a chunk for some hundreds that follow each other, and none where there is no document.
    {[
      let numbers = Chunks.create (fun () -> Array.make 256 0) in
      let add number = let chunk = Chunks.get numbers (number / 256) in chunk.(number mod 256) <- chunk.(number mod 256) + 1 in
      List.iter add [ 3; 4; 3; 1_000_000_000 ]
    ]} *)

type 'a t

val create : (unit -> 'a) -> 'a t
(** This makes an empty chunk. *)

val get : 'a t -> int -> 'a
(** The one with this number, which is there from now on. *)

val find : 'a t -> int -> 'a option
(** The one with this number, if it is there. Both are fastest for the same as the last time. *)
