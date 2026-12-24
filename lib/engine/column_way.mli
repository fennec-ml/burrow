(** To calculate with the columns of an index, so that nobody has to go to the documents. An answer is the same as on any other way, and comes in the same
    order: both are in the order of the records.

    {[
      let plan = Way.plan w c records selector Query.Sorter.none ~reading:true ~wanted:max_int in
      let usual = Way.weight w c records plan in
      match Column_way.choose w c records selector ~usual ~calculation:(Query.Calculation.of_ wanted ?collation) with
      | Some columns -> Column_way.read w records columns (Way.followed w c selector columns.plan) calculation
      | None -> follow plan
    ]} *)

type t = private {
  index : Catalog.index;
  calculation : Query.Calculation.t;
  plan : Way.plan;  (** all there is in the index, for who wants to know how it is done *)
  takes : int;  (** so much, in the measure of {!Way.costs} *)
}

val choose :
  _ Catalog.work -> Catalog.collection -> Store.db -> Query.Matcher.t -> usual:Way.weight ->
  calculation:(?test:Query.Selector.test -> unit -> Query.Calculation.t option) -> t option
(** If there is an index of columns, and it takes less to go through that than to the documents to which the usual plan leads. What it does not have of a
    document is looked up there, which has its price. A calculation that needs whole documents is left to the usual plan. But if the work names an index of
    columns it is that one, whatever it takes. *)

val read : _ Catalog.work -> Store.db -> t -> Way.t -> Burrow_raw.Calculate.t -> unit
(** Has all documents come to the calculation, to which none has come before. *)
