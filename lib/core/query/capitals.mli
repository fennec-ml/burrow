(** Which letters have a small one. {!Letters} asks for them.

    It stands by itself, for JavaScript has such a table of its own, and this one weighs as much as a tenth of MongoDB's selectors. *)

val table : int array Lazy.t
(** Three numbers at a time: from which letter to which, and how far it is from each to its small letter. Where that is the next one, only
    every second is meant. This is Unicode 14, as MongoDB has it. *)
