(* The conversions that Burrow uses. OCaml's own know all there are, and weigh as much as MongoDB's update language. *)

open CamlinternalFormatBasics

external of_int : string -> int -> string = "caml_format_int"
external of_int64 : string -> int64 -> string = "caml_int64_format"
external of_float : string -> float -> string = "caml_format_float"

let unknown () = invalid_arg "Printf"

let width : type x y. (x, y) padding -> string = function
  | No_padding -> ""
  | Lit_padding (Left, n) -> "-" ^ string_of_int n
  | Lit_padding (Right, n) -> string_of_int n
  | Lit_padding (Zeros, n) -> "0" ^ string_of_int n
  | Arg_padding _ -> unknown ()

let whole padding conversion =
  let flag, letter = match conversion with Int_d | Int_i -> ("", "d") | Int_u -> ("", "u") | Int_x -> ("", "x") | Int_Cx -> ("#", "x") | _ -> unknown () in
  "%" ^ flag ^ width padding ^ letter

let kind = function Float_flag_, Float_e -> "e" | Float_flag_, Float_f -> "f" | Float_flag_, Float_g -> "g" | _ -> unknown ()

(* [said] has what is known so far, the last first *)
let rec go : type a r. (string -> r) -> string list -> (a, unit, string, string, string, r) fmt -> a =
 fun over said fmt ->
  match fmt with
  | End_of_format -> over (String.concat "" (List.rev said))
  | String_literal (s, rest) -> go over (s :: said) rest
  | Char_literal (c, rest) -> go over (String.make 1 c :: said) rest
  | String (No_padding, rest) -> fun s -> go over (s :: said) rest
  | Caml_string (No_padding, rest) -> fun s -> go over ("\"" :: String.escaped s :: "\"" :: said) rest
  | Char rest -> fun c -> go over (String.make 1 c :: said) rest
  | Int (conversion, No_padding, No_precision, rest) -> fun n -> go over (of_int (whole No_padding conversion) n :: said) rest
  | Int (conversion, (Lit_padding _ as padding), No_precision, rest) -> fun n -> go over (of_int (whole padding conversion) n :: said) rest
  | Int64 (conversion, (Lit_padding _ as padding), No_precision, rest) -> fun n -> go over (of_int64 (whole padding conversion) n :: said) rest
  | Int64 (conversion, No_padding, No_precision, rest) -> fun n -> go over (of_int64 (whole No_padding conversion) n :: said) rest
  | Float (conversion, No_padding, No_precision, rest) -> fun f -> go over (of_float ("%" ^ kind conversion) f :: said) rest
  | Float (conversion, No_padding, Lit_precision p, rest) ->
    fun f -> go over (of_float ("%." ^ string_of_int p ^ kind conversion) f :: said) rest
  | Float (conversion, No_padding, Arg_precision, rest) ->
    fun p f -> go over (of_float ("%." ^ string_of_int p ^ kind conversion) f :: said) rest
  | _ -> unknown ()

let ksprintf over (Format (fmt, _) : ('a, unit, string, 'r) format4) : 'a = go over [] fmt
let sprintf fmt = ksprintf Fun.id fmt
let bprintf buffer fmt = ksprintf (Buffer.add_string buffer) fmt
