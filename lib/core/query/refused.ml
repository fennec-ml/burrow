exception Refused of int * string

let refuse code format = Printf.ksprintf (fun why -> raise (Refused (code, why))) format
let duplicate_key = 11000
let failed_validation = 121

let duplicate ~index key =
  refuse duplicate_key "E11000 duplicate key error index: %s dup key: %s" index (String.concat ", " (List.map Bson.to_string key))

let invalid doc =
  refuse failed_validation "Document failed validation: %s" (match Bson.get doc "_id" with Some id -> Bson.to_string id | None -> "new")

let () = Printexc.register_printer (function Refused (code, why) -> Some (Printf.sprintf "MongoDB error %d: %s" code why) | _ -> None)
