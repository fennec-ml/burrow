(** The accumulators of [$group] and of windows: [$sum], [$push], [$topN] and the others.

    {[
      let prices = Accumulator.compile "$sum" (Bson.str "$price") in
      let total = prices.make Bson.null in
      List.iter (fun order -> total.add (prices.take order)) orders;
      total.result ()
    ]} *)

type t = {
  take : Bson.t -> Bson.t;  (** what counts of a document *)
  make : Bson.t -> Fold.t;  (** a fresh one for the group with this key, on which the [n] of [$firstN] can depend *)
  slide : unit -> Slide.t;  (** a fresh one for a window that moves on *)
}

val compile : ?vars:Expr.vars -> ?window:bool -> string -> Bson.t -> t
(** A [window] has no key, and some numbers of its own for what is wrong.
    @raise Refused.Refused for an operator that is none, or arguments it does not take *)

val of_group : ?vars:Expr.vars -> string * Bson.t -> t
(** From a field of [$group], as [("total", {$sum: "$price"})]. *)
