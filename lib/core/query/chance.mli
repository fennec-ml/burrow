(** Conditions that are left to chance: a [$sampleRate], and what asks for a [$rand]. *)

val once_more : Matcher.t -> Matcher.t
(** What is asked again of a document that was found before: all but these, which were drawn then. *)
