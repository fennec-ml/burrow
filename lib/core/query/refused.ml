exception Refused of int * string

let refuse code format = Printf.ksprintf (fun why -> raise (Refused (code, why))) format
let unlinked code what library =
  raise (Refused (code, "no " ^ what ^ " here: link burrow." ^ library ^ " and call Burrow_" ^ library ^ ".install () first"))

let duplicate_key = 11000
let failed_validation = 121

let duplicate ~index ~keys:(_ : Bson.t) key =
  let field (name, v) = name ^ ": " ^ Bson.to_string v in
  refuse duplicate_key "E11000 duplicate key error index: %s dup key: { %s }" index (String.concat ", " (List.map field key))

let () = Printexc.register_printer (function Refused (code, why) -> Some (Printf.sprintf "MongoDB error %d: %s" code why) | _ -> None)
