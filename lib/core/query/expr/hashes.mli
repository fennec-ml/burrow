(** Hashes: [{$hexHash: {input: "abc", algorithm: "md5"}}] is ["900150983CD24FB0D6963F7D28E17F72"], and [$toHashedIndexKey] is what a
    hashed index has for a value. *)

val find : string -> (Term.call -> Term.t) option
(** The operator of this name, as ["$hash"]. *)
