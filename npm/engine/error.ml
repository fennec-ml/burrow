(* What was raised, as the Error that JavaScript expects. *)

external throw : Js.t -> 'a = "caml_throw_js_exception"

let of_exn e =
  let code, why =
    match e with
    | Refused.Refused (code, why) -> (code, why)
    | Json.Parse_error why -> (9, why)
    | Failure why | Invalid_argument why -> (1, why) (* MongoDB's InternalError *)
    | _ -> (1, "This should not happen")
  in
  (* js_of_ocaml keeps what JavaScript threw *)
  match Js.(get (any e) (text "js_error")) with
  | error when not Js.(same error undefined) -> error
  | _ -> Js.(make (get Value.classes (text "MongoError")) [| text why; int code |])

let throw e = throw (of_exn e)

(* to nobody who could catch it: the page hears of it, and who caused it goes on *)
let throw_later e = ignore Js.(call (expr "queueMicrotask") [| any (fun () -> throw e) |])
