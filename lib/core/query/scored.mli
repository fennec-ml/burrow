(** What is known of a document beside its fields, on its way through a query: how well it answers a [$text], the score that a [$score] gives it, how far away
    it is. [{$meta: "textScore"}] asks for such a thing by its name.

    What asks can stand behind several stages. So it goes along in the document itself: as its first field, under a name that no other can have. It is there
    only if something asks for it, and nobody outside sees it. {!Vars.t} says what can be asked for.

    {[
      let doc = Query.Scored.put (Some 1.5) (Bson.doc [ ("a", Bson.int 1) ]) in
      Query.Scored.find "textScore" doc = Float 1.5 && Query.Scored.bare doc = Bson.doc [ ("a", Bson.int 1) ]
    ]} *)

(** {2 In a document} *)

val set : (string * Bson.t) list -> Bson.t -> Bson.t
(** With these, by their names, in the place of those that it had. *)

val put : float option -> Bson.t -> Bson.t
(** With the score of a text, or as it is, if there is none. *)

val find : string -> Bson.t -> Bson.t
(** {!none} where there is none. *)

val none : Bson.t
(** As an expression has a field that is missing. *)

val bare : Bson.t -> Bson.t
(** The document as others know it. *)

val carry : Bson.t -> Bson.t -> Bson.t
(** Gives what is known of the first to the second, which was made of it. *)

val field : string
(** The name of that field. *)

(** {2 What is asked for} *)

val asked : Bson.t -> string list
(** The names in a projection, a sort or stages. *)

val is_asked : Bson.t -> bool
(** Whether that of a text is among them: ["textScore"], or ["score"], which is the one of whatever gave one last. *)

val names : string list
(** What can be there. *)

val text : (string * Vars.known) list
(** What there is behind a [$text]. *)

val lost : (string * Vars.known) list
(** Nothing, where it is no mistake to ask: in the [$expr] of a selector, and in an update. *)

val refuse : string -> 'a
(** For who asks for it by this name where it is not.
    @raise Refused.Refused *)

val check : (string * Vars.known) list -> string list -> unit
(** Refuses the first of these names that is not known. *)

val is_beside : (string * Vars.known) list -> bool
(** Whether something of it can lie beside a document. *)

(** {2 In a pipeline} *)

type stage = string * Bson.t
(** Its name, and what it is given. *)

val along :
  wanted:string list -> in_facet:bool -> later:stage list -> (string * Vars.known) list -> stage list ->
  ((string * Vars.known) list * stage list) list * (string * Vars.known) list
(** What each of these stages can ask for, with the stages behind it, and what is known behind the last one.
    @param wanted what anybody asks for. The rest does not come along
    @param later what the documents come to behind the last one *)

val given : wanted:string list -> later:stage list -> stage -> string list
(** What a stage puts beside a document, or in the case of a [$text] and a [$geoNear] is to put there, given the stages behind it. *)

val needed : stage list -> string list
(** What stages ask of the documents that come to the first of them. *)

val for_both : stage list -> stage list
(** The first of these stages, as far as MongoDB has them done by the pipeline of a [$unionWith] right before them, too. For them it is a mistake to ask for
    what only one side has. *)

val first_pipeline : Bson.t -> Bson.t list
(** Which of the pipelines that a [$rankFusion] or [$scoreFusion] is given takes the documents that come to it: the first one by name. *)
