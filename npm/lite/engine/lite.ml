(* What the lite edition says of what it does not have. *)

let without what = Refused.refuse 224 "there are no %s in the lite edition of this package, but in the whole one" what
