(** How well a document answers a [$text], on its way through a query.

    What reads it, a [{$meta: "textScore"}], can stand behind several stages. So it goes along in the document itself: as its first field, under a name that no
    other can have. It is there only if something asks for it, and nobody outside sees it. {!Vars.t} says whether there can be one.

    {[
      let doc = Query.Scored.put (Some 1.5) (Bson.doc [ ("a", Bson.int 1) ]) in
      Query.Scored.find doc = Float 1.5 && Query.Scored.bare doc = Bson.doc [ ("a", Bson.int 1) ]
    ]} *)

val put : float option -> Bson.t -> Bson.t
(** As it is, if there is no score. *)

val find : Bson.t -> Bson.t
(** {!none} where there is none. *)

val none : Bson.t
(** As an expression has a field that is missing. *)

val bare : Bson.t -> Bson.t
(** The document as others know it. *)

val carry : Bson.t -> Bson.t -> Bson.t
(** Gives that of the first to the second, which was made of it. *)

val field : string
(** The name. *)

val is_name : string -> bool
(** What a [$meta] can call it: ["textScore"], or ["score"]. *)

val is_asked : Bson.t -> bool
(** Whether a projection, a sort or a stage has the [$meta] in it. *)

val refuse : string -> 'a
(** For who asks for it by this name where there can be none, which its {!Vars.t} say.
    @raise Refused.Refused (40218) *)
