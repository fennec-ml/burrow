(** The first so many of all that comes by, in an order: what [$limit] leaves of a [$sort], and what [$topN] and [$minN] keep.

    {[
      let oldest = Query.Best.make 3 (fun a b -> Int.compare b.age a.age) in
      List.iter (Query.Best.add oldest) people;
      Query.Best.list oldest
    ]} *)

type 'a t

val make : ?later:bool -> ?prefix:('a -> int) -> int -> ('a -> 'a -> int) -> 'a t
(** Of equals the one that came first goes first, or with [later] the one that came last. [prefix] is for {!Merge_sort.by}. *)

val add : 'a t -> 'a -> unit
(** One comparison for what is not among them. No more than twice as many are held. *)

val list : 'a t -> 'a list
(** In order. More can be added after it. *)
