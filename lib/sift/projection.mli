(** Some of the fields of a type, as [{fields: {item: 1, total: 1}}] asks for them. What comes back is an object with these and nothing else, so what was
    not asked for cannot be used by mistake: the compiler does not know it.

    {[
      let names = Db.project orders Order.([%fields item; total]) () in
      List.iter (fun o -> Printf.printf "%s %.2f\n" o#item o#total) names
    ]}

    [author / name] is a field of an embedded type, and is read as [o#author#name]. [slice comments 5] is the beginning of a list, [slice comments 10 5] a part of
    it, and [matched positions] of a list only the item that the query has found. *)

type 'o t

val v : fields:(string * Bson.t) list -> decode:(Bson.t -> ('o, Sift.error list) result) -> 'o t
(** What [[%fields …]] writes. *)

val to_bson : _ t -> Bson.t
val decode : 'o t -> Bson.t -> ('o, Sift.error list) result

val with_id : _ t -> Bson.t
(** As {!to_bson}, and with the [_id] in any case, for whoever tells documents apart by it. *)
