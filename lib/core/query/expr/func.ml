open Refused
open Term

let scripts c = Script.of_ c.scope.vars.scripts
let fields code c = match c.arg with Document given -> given | v -> refuse code "%s requires an object as an argument, found: %s" c.op (Schema.type_name v)

(* The text of a function is not computed, however simple that would be. *)
let text ~wrong ~computed : Bson.t -> string = function
  | String text when String.starts_with ~prefix:"$" text -> computed ()
  | Document [ (("$literal" | "$const"), (String text | Code text)) ] | String text | Code text -> text
  | Document [ (("$literal" | "$const"), _) ] -> wrong ()
  | Document _ | Array _ -> computed ()
  | _ -> wrong ()

let read c =
  let scripts = scripts c and given = fields 31260 c in
  let need code name what = match List.assoc_opt name given with Some v -> v | None -> refuse code "The %s must be specified." what in
  let wrong () = refuse 31262 "The body function must evaluate to type string or code" in
  let computed () = refuse 31432 "The body function must be a constant expression" in
  let call = Script.func scripts (text ~wrong ~computed (need 31261 "body" "body function")) ~kept:false in
  let args = build c (need 31263 "args" "args field") in
  if need 31418 "lang" "lang field" <> String "js" then refuse 31419 "Currently the only supported language specifier is 'js'.";
  (* also with arguments that are always the same, it is called for each document: what it gives can be something else then *)
  opaque (fun env -> match value env args with Array args -> call args | _ -> refuse 31266 "The args field must be of type array")

let emitting c =
  let scripts = scripts c and given = fields 31221 c in
  let emitting =
    match List.assoc_opt "eval" given with
    | Some (String text | Code text) -> Script.emitting scripts text
    | Some _ -> refuse 31224 "The map function must be of type string or code"
    | None -> refuse 31222 "The map function must be specified."
  in
  let this = match List.assoc_opt "this" given with Some e -> build c e | None -> refuse 31223 "%s requires 'this' to be specified" c.op in
  opaque (fun env -> match value env this with Document _ as this -> Array (emitting this) | _ -> refuse 31225 "'this' must be an object.")
