(* The random numbers of the browser. *)

module State = struct
  type t = unit

  let make_self_init () = ()

  let float () scale =
    let some = Js.(meth (expr "crypto") "getRandomValues" [| make (expr "Uint32Array") [| int 1 |] |]) in
    scale *. Js.to_float (Js.item some 0) /. 4294967296.

  let int () n = int_of_float (float () (float_of_int n))
end
