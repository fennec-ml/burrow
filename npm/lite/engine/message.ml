(* The lite edition has values as JSON in what it says. *)

let value = Bson.to_string
let closely = value
let brief ~most:_ = value
let for_others command = command
let hex data = data
let sort_key data = data
let uuid data = data
