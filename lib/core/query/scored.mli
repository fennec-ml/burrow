(** How well a document answers a [$text], on its way through a query.

    What reads it, a [{$meta: "textScore"}], can stand behind several stages. So it goes along in the document itself: as its first field, under a name that no
    other can have. It is there only if something asks for it, and nobody outside sees it. {!Vars.t} says whether there can be one.

    {[
      let doc = Scored.put 1.5 (Bson.doc [ ("a", Bson.int 1) ]) in
      Scored.find doc = Float 1.5 && Scored.bare doc = Bson.doc [ ("a", Bson.int 1) ]
    ]} *)

val put : float -> Bson.t -> Bson.t

val find : Bson.t -> Bson.t
(** {!Fold.missing} where there is none. *)

val bare : Bson.t -> Bson.t
(** The document as others know it. *)

val carry : Bson.t -> Bson.t -> Bson.t
(** Gives that of the first to the second, which was made of it. *)

val field : string
(** The name. *)

val is_asked : Bson.t -> bool
(** Whether a projection, a sort or a stage has the [$meta] in it. *)
