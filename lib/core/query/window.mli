(** [$setWindowFields] and [$fill]: what a document gets from those around it.

    {[
      let running_total =
        Window.set_fields
          (Bson.doc
             [ ("partitionBy", Bson.str "$account"); ("sortBy", Bson.doc [ ("day", Bson.int 1) ]);
               ("output",
                Bson.doc
                  [ ("balance",
                     Bson.doc
                       [ ("$sum", Bson.str "$amount");
                         ("window", Bson.doc [ ("documents", Bson.array [ Bson.str "unbounded"; Bson.str "current" ]) ]) ]) ]) ])
      in
      Flow.run running_total (List.to_seq bookings)
    ]} *)

val set_fields : ?vars:Vars.t -> Bson.t -> Flow.stage
(** The partitions come out in the order of their keys. *)

val fill : ?vars:Vars.t -> Bson.t -> (string * Bson.t) list
(** The stages that a [$fill] stands for: a method is a function of [$setWindowFields], and a value is what [$addFields] puts where there is
    nothing. *)
