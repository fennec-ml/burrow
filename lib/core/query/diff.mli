(** Documents as an observer sees them: by their id, field by field.

    {[
      let updated, removed = Query.Diff.diff_fields ~old_doc:was ~new_doc:now in
      Query.Diff.merge_doc copy ~updated ~removed
    ]} *)

val id_to_string : Bson.t -> string
(** A string or an ObjectId is itself, anything else as {!Bson.to_string} shows it. *)

val doc_id : Bson.t -> string
(** That of the [_id], or [""]. *)

val fields_without_id : Bson.t -> Bson.t

val diff_fields : old_doc:Bson.t -> new_doc:Bson.t -> (string * Bson.t) list * string list
(** The fields that are new or have another value, and the names of those that are gone. Only the outermost ones, and never
    [_id]. *)

val merge_doc : Bson.t -> updated:(string * Bson.t) list -> removed:string list -> Bson.t
(** Applies what {!diff_fields} says. Fields keep their places, and new ones go to the end. *)
