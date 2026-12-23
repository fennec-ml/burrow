(** [$densify]: makes the documents that are missing between the others.

    {[
      let each_hour = Bson.doc [ ("step", Bson.int 1); ("unit", Bson.str "hour"); ("bounds", Bson.str "full") ] in
      let stage = Densify.densify (Bson.doc [ ("field", Bson.str "at"); ("range", each_hour) ]) in
      Flow.run stage (List.to_seq measurements)
    ]}

    Where partitions go on after their last document, they do it after all the documents. *)

val densify : ?vars:Vars.t -> Bson.t -> Flow.stage
