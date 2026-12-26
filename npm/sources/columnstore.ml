(* What lies in memory as values is read as fast without one. *)

let is_one = List.exists (fun (_, v) -> v = Bson.String "columnstore")
let check _ _ = Refused.refuse 67 "there are no indexes of columns in this package"
let paths _ = [||]
