(* What was raised, as the Error that JavaScript expects. *)

external throw_js : Js.t -> 'a = "caml_throw_js_exception"

(* Of an error that nobody catches one sees the line that made it. So values.js does that, which can be read. *)
let refuse ?(more = Bson.Null) code why = Js.(own (call (get Value.classes (text "refuse")) [| text why; int code; Value.to_js ~big:false more |]))

let throw e =
  match (Js.(get (any e) (text "js_error")), e) with
  (* js_of_ocaml keeps what JavaScript threw *)
  | error, _ when not Js.(same error undefined) -> throw_js error
  | _, Refused.Refused (11000, why) -> refuse 11000 why ~more:!Refused.taken
  | _, Refused.Refused (code, why) -> refuse code why
  | _, Json.Parse_error why -> refuse 9 why
  | _, (Failure why | Invalid_argument why) -> refuse 1 why (* MongoDB's InternalError *)
  | _ -> refuse 1 "This should not happen"

(* to nobody who could catch it: the page hears of it, and who caused it goes on *)
let throw_later e = ignore Js.(call (expr "queueMicrotask") [| any (fun () -> throw e) |])
