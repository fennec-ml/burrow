(* The random numbers of the browser. They come many at a time, for one alone takes it as long. *)

module State = struct
  type t = { some : Js.t; mutable used : int }

  let many = 1024
  let make_self_init () = { some = Js.(make (expr "Uint32Array") [| int many |]); used = many }

  let float t scale =
    if t.used = many then begin
      ignore Js.(meth (expr "crypto") "getRandomValues" [| t.some |]);
      t.used <- 0
    end;
    let n = Js.(to_float (item t.some t.used)) in
    t.used <- t.used + 1;
    scale *. n /. 4294967296.

  let int t n = int_of_float (float t (float_of_int n))
end
