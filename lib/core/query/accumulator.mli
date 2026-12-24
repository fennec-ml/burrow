(** The accumulators of [$group] and of windows: [$sum], [$push], [$topN] and the others.

    {[
      let prices = Accumulator.compile "$sum" (Bson.str "$price") in
      let total = prices.make Bson.null in
      List.iter (fun order -> total.add (prices.take order)) orders;
      total.result ()
    ]} *)

(** What it makes of which values, for who has those of many documents at once: a {!Grouping.fold}. *)
type what =
  | Sum of Expr.t
  | Average of Expr.t
  | Min of Expr.t
  | Max of Expr.t
  | First of Expr.t
  | Last of Expr.t
  | Push of Expr.t
  | Add_to_set of Expr.t
  | Deviation_of_all of Expr.t
  | Deviation_of_some of Expr.t
  | Other

type t = {
  what : what;
  take : Bson.t -> Bson.t;  (** what counts of a document *)
  make : Bson.t -> Fold.t;  (** a fresh one for the group with this key, on which the [n] of [$firstN] can depend *)
  slide : unit -> Slide.t;  (** a fresh one for a window that moves on *)
}

val compile : ?vars:Vars.t -> ?window:bool -> string -> Bson.t -> t
(** A [window] has no key, and some numbers of its own for what is wrong.
    @raise Refused.Refused for an operator that is none, or arguments it does not take *)

val of_group : ?vars:Vars.t -> string * Bson.t -> t
(** From a field of [$group], as [("total", {$sum: "$price"})]. *)
