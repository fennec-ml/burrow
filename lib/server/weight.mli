(** [dataSize]: how much the documents of a collection weigh, or those of a part of it that lie between two keys of an index.

    {[
      (* { dataSize: "shop.orders", keyPattern: { year: 1 }, min: { year: 2024 }, max: { year: 2025 } } *)
      Weight.run ask (* { size: 48213, numObjects: 410, millis: 1, estimate: false } *)
    ]} *)

val fields : (string * Fields.kind) list
val run : Ask.t -> Answer.t
