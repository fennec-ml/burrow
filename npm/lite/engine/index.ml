(* The lite edition has no indexes: it looks at all documents. *)

let create _ _ _ : string = Lite.without "indexes"
let drop _ _ : unit = Lite.without "indexes"
let all _ : Bson.t list = Lite.without "indexes"
