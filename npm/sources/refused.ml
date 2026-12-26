(* MongoDB's driver has the key that is taken in fields of the error, and not only in its text. *)

include Refusal

let taken = ref Bson.Null

let duplicate ~index ~keys key =
  taken := Bson.doc [ ("keyPattern", keys); ("keyValue", Document key) ];
  Refusal.duplicate ~index ~keys key
