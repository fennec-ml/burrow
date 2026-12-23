(* The part of [re] that Burrow uses, as JavaScript's own expressions. They look at the bytes of a text, as MongoDB's do. *)

type t = string
type re = { tests : Js.t; finds : Js.t Lazy.t }

let byte c = Printf.sprintf "\\x%02x" (Char.code c)
let char = byte
let rg a b = "[" ^ byte a ^ "-" ^ byte b ^ "]"
let empty = "[]"
let seq = String.concat ""
let alt = function [] -> empty | [ t ] -> t | l -> "(?:" ^ String.concat "|" l ^ ")"
let repn t least most = Printf.sprintf "(?:%s){%d,%s}" t least (match most with Some n -> string_of_int n | None -> "")
let greedy = Fun.id
let non_greedy t = t ^ "?"
let group t = "(" ^ t ^ ")"
let bos = "^"
let eos = "$"
let bol = "(?<![^\\n])"
let eol = "(?![^\\n])"
let leol = "(?=\\n?$)"

let compile t =
  let expression flags = Js.(make (expr "RegExp") [| byte_text t; byte_text flags |]) in
  (* d is for the places of the groups and g to begin anywhere, and both have their price *)
  { tests = expression ""; finds = lazy (expression "dg") }

let execp re s = Js.(to_bool (meth re.tests "test" [| byte_text s |]))

let exec_opt ?(pos = 0) re s =
  let re = Lazy.force re.finds in
  Js.set re (Js.text "lastIndex") (Js.int pos);
  match Js.(meth re "exec" [| byte_text s |]) with
  | m when Js.(same m null) -> None
  | m ->
    let place p = if Js.(same p undefined) then (-1, -1) else Js.(to_int (item p 0), to_int (item p 1)) in
    Some (Array.of_list (List.map place (Js.to_list (Js.get m (Js.text "indices")))))

module Group = struct
  let all_offset places = places
end
