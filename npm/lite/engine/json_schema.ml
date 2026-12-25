(* The lite edition checks no documents against a schema. *)

let compile _ = Lite.without "JSON schemas"
let reads _ = None
