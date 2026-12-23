(* JavaScript's tables. They know a key by its identity, so it is a string or a number here. *)

type ('k, 'v) t = Js.t

let create () : ('k, 'v) t = Js.(make (expr "Map") [||])

let find_opt (t : ('k, 'v) t) (key : 'k) : 'v option =
  match Js.(meth t "get" [| any key |]) with v when Js.(same v undefined) -> None | v -> Some (Js.own v)

let mem (t : ('k, 'v) t) (key : 'k) = Js.(to_bool (meth t "has" [| any key |]))
let replace (t : ('k, 'v) t) (key : 'k) (v : 'v) = ignore Js.(meth t "set" [| any key; any v |])
let remove (t : ('k, 'v) t) (key : 'k) = ignore Js.(meth t "delete" [| any key |])
let clear (t : ('k, 'v) t) = ignore Js.(meth t "clear" [||])

let bindings (t : ('k, 'v) t) : ('k * 'v) list =
  List.map (fun entry -> Js.(own (item entry 0), own (item entry 1))) (Js.to_list Js.(meth (expr "Array") "from" [| t |]))
