type t = (string * Bson.t) list

let asc f = [ (Sift.field_name f, Bson.int 1) ]
let desc f = [ (Sift.field_name f, Bson.int (-1)) ]
let by keys = List.concat keys
let raw (b : Bson.t) : t = match b with Bson.Document keys -> keys | _ -> invalid_arg "Sort.raw takes a document, as {score: -1}"
let to_bson (keys : t) : Bson.t = Bson.Document keys
