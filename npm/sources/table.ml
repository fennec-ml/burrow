(* JavaScript's tables. They find strings and numbers by what they are, and anything else only by where it is. *)

type ('k, 'v) t = Map of Js.t [@@unboxed]

let create () = Map Js.(make (expr "Map") [||])

let find_opt (Map t : ('k, 'v) t) (key : 'k) : 'v option =
  match Js.(meth t "get" [| any key |]) with v when Js.(same v undefined) -> None | v -> Some (Js.own v)

let mem (Map t : ('k, 'v) t) (key : 'k) = Js.(to_bool (meth t "has" [| any key |]))
let replace (Map t : ('k, 'v) t) (key : 'k) (v : 'v) = ignore Js.(meth t "set" [| any key; any v |])
let remove (Map t : ('k, 'v) t) (key : 'k) = ignore Js.(meth t "delete" [| any key |])
let clear (Map t) = ignore Js.(meth t "clear" [||])

let bindings (Map t : ('k, 'v) t) : ('k * 'v) list =
  List.map (fun entry -> Js.(own (item entry 0), own (item entry 1))) (Js.to_list Js.(meth (expr "Array") "from" [| t |]))
