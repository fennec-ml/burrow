(** The short way to the sort key of English text, which most languages sort the same: one or two bytes for each letter, and then how
    many they are.
    {[
      let table = Plain.table order settings in
      Plain.key table "abc" = Some "\x29\x2b\x2d\x01\x07"
    ]}
    lib/raw/collate.c goes the same way with the same table. *)

val table : Order.t -> Query.Collation.settings -> string
(** Empty if these settings ask for more. Otherwise three bytes that say how many levels there are, whether two characters can be one
    letter, and nothing; then for each character of ASCII how many bytes its primary weight has, these two, and its third weight; and
    if the second byte says so a bit for each two characters that can be one letter. *)

val key : string -> string -> string option
(** [None] if the text has something else in it. *)
