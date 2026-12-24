(* Documents written byte by byte, for what no value of OCaml's becomes: a DBPointer, which nobody writes any more, or an element that is broken. *)

let int32 n = String.init 4 (fun i -> Char.chr ((n lsr (8 * i)) land 255))
let element kind name bytes = Printf.sprintf "%c%s\000%s" (Char.chr kind) name bytes
let document elements = let all = String.concat "" elements in int32 (String.length all + 5) ^ all ^ "\000"
let of_value v name = let all = Codec.encode (Bson.doc [ (name, v) ]) in String.sub all 4 (String.length all - 5)
let object_ elements name = element 0x03 name (document elements)
let array elements name = element 0x04 name (document (List.mapi (fun i element -> element (string_of_int i)) elements))
let pointer ?(to_ = "x") id name = element 0x0c name (int32 2 ^ to_ ^ "\000" ^ String.make 11 '\000' ^ id)
