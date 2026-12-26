(* OCaml's own reads channels too, and brings printf along for that. *)

external of_part : string -> int -> int -> string = "caml_md5_string"

let string s = of_part s 0 (String.length s)
