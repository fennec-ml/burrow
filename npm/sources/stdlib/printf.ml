(* A format is only its text here. OCaml's own is also taken apart while it is compiled, and both would be in the program, each as
   long as the other. Nothing says here that what follows a text fits it, but lib/core is compiled with OCaml's own as well. *)

external of_int : string -> int -> string = "caml_format_int"
external of_int64 : string -> int64 -> string = "caml_int64_format"
external of_float : string -> float -> string = "caml_format_float"
external fitting : 'a -> 'b = "%identity"

(* [said]: what has become of the text up to [at] *)
let rec go over said text at =
  match String.index_from_opt text at '%' with
  | None -> fitting (over (said ^ String.sub text at (String.length text - at)))
  | Some start ->
    let rec letter i = match text.[i] with '0' .. '9' | '.' | '*' | '#' | '-' | 'L' -> letter (i + 1) | _ -> i in
    let last = letter (start + 1) in
    let said = said ^ String.sub text at (start - at) and conversion = String.sub text start (last + 1 - start) in
    let on more = go over (said ^ more) text (last + 1) in
    match (text.[last - 1], text.[last]) with
    | _, '%' -> on "%"
    | _, 's' -> fitting on
    | _, 'S' -> fitting (fun s -> on ("\"" ^ String.escaped s ^ "\""))
    | _, 'c' -> fitting (fun c -> on (String.make 1 c))
    | 'L', ('d' | 'i' | 'u' | 'x') -> fitting (fun n -> on (of_int64 conversion n))
    | _, ('d' | 'i' | 'u' | 'x') -> fitting (fun n -> on (of_int conversion n))
    | '*', (('e' | 'g') as letter) -> fitting (fun digits x -> on (of_float ("%." ^ string_of_int digits ^ String.make 1 letter) x))
    | _, ('e' | 'f' | 'g') -> fitting (fun x -> on (of_float conversion x))
    | _ -> invalid_arg "Printf"

let ksprintf over text = go over "" text 0
let sprintf text = ksprintf Fun.id text
let bprintf buffer text = ksprintf (Buffer.add_string buffer) text
