(** What is to be done in several places, and in each of them by one after the other.

    Those who find somebody at work in one of their places wait. Then all who have waited go together, whatever places they need, and the first of them does it
    for all. That pays where the work costs about the same for many as for one, like a trip to the disk. Nobody goes past others who came before and need one
    of the same places, so nobody waits for ever.

    {[
      let shelves = Jointly.none ()
      let fetch shelf book =
        Jointly.go shelves [ shelf ] book (fun books ~leave ->
            let found = List.map (fun book -> Ok (String.uppercase_ascii book)) books in
            leave ();
            found)
    ]} *)

type ('place, 'part, 'result) t

val none : unit -> ('place, 'part, 'result) t

val go : ('place, 'part, 'result) t -> 'place list -> 'part -> ('part list -> leave:(unit -> unit) -> ('result, exn) result list) -> 'result
(** What the function gives for this part, or raises. All call it with a function that does the same, and it gets the parts of all who go together, in the
    order in which they came. Until it calls [leave], or returns, nobody else is in any of their places.

    It may raise before that if nothing is done yet, as when the fiber that it runs in is cancelled while it waits: then only this one has failed, and
    the others go again. Those who are cancelled while they wait are not in it. *)
