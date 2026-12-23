(* How numbers and bytes are written. *)

(* There is nothing of that type the value could become: refused, unless there is an [onError]. *)
exception Unfit

let unfit () = raise_notrace Unfit
let or_unfit = function Some x -> x | None -> unfit ()

(* ---- numbers as text -------------------------------------------------------------------- *)

let digit = function '0' .. '9' as c -> Char.code c - 48 | 'a' .. 'z' as c -> Char.code c - 87 | 'A' .. 'Z' as c -> Char.code c - 55 | _ -> 99

(* put together below zero, where 64 bits have room for one number more than above *)
let whole_of_text base s =
  let n = String.length s in
  let negative = n > 0 && s.[0] = '-' in
  let first = if negative || (n > 0 && s.[0] = '+') then 1 else 0 in
  let rec go i sum =
    if i < n then
      let d = digit s.[i] in
      if d >= base || sum < Int64.(div (add min_int (of_int d)) (of_int base)) then unfit ()
      else go (i + 1) Int64.(sub (mul sum (of_int base)) (of_int d))
    else if negative then sum
    else if sum = Int64.min_int then unfit ()
    else Int64.neg sum
  in
  if n = first then unfit () else go first 0L

let text_of_whole base n =
  let base = Int64.of_int base in
  let rec go n text =
    let text = String.make 1 "0123456789ABCDEF".[abs (Int64.to_int (Int64.rem n base))] ^ text in
    match Int64.div n base with 0L -> text | rest -> go rest text
  in
  (if n < 0L then "-" else "") ^ go n ""

(* a double that is as good as the decimal: not infinite, and not smaller than [least] *)
let nearest ~least d f =
  match (d : Decimal.t) with
  | Finite _ when Float.is_finite f && (Float.abs f >= least || Decimal.(compare d zero) = 0) -> f
  | Finite _ -> unfit ()
  | Infinity _ | Nan -> f

let float_of_text s =
  let d = or_unfit (Decimal.of_string s) in
  nearest ~least:(Float.succ 0.) d (float_of_string s)

(* ---- bytes as text ------------------------------------------------------------------------ *)

let hex s = String.init (2 * String.length s) (fun i -> "0123456789ABCDEF".[(Char.code s.[i / 2] lsr if i land 1 = 0 then 4 else 0) land 15])

let of_hex s =
  if String.length s land 1 = 1 || String.exists (fun c -> digit c > 15) s then unfit ();
  String.init (String.length s / 2) (fun i -> Char.chr ((16 * digit s.[2 * i]) + digit s.[(2 * i) + 1]))

let uuid data =
  let s = String.lowercase_ascii (hex data) in
  String.concat "-" (List.map (fun (from, n) -> String.sub s from n) [ (0, 8); (8, 4); (12, 4); (16, 4); (20, 12) ])

let of_uuid s =
  let parts = String.split_on_char '-' s in
  if List.map String.length parts = [ 8; 4; 4; 4; 12 ] then of_hex (String.concat "" parts) else unfit ()

let base64_url s = String.map (function '+' -> '-' | '/' -> '_' | c -> c) (List.hd (String.split_on_char '=' (Base64.encode s)))

(* {!Base64.decode} reads either alphabet, however it is padded *)
let of_base64 s =
  let is_foreign c = c = '-' || c = '_' in
  if String.length s land 3 <> 0 || String.ends_with ~suffix:"===" s || String.exists is_foreign s then unfit ();
  or_unfit (Base64.decode s)

let of_base64_url s =
  let plain = function '-' -> '+' | '_' -> '/' | '+' | '/' -> unfit () | c -> c in
  of_base64 (String.map plain s ^ String.make ((-String.length s) land 3) '=')

(* ---- numbers as bytes ---------------------------------------------------------------------- *)

let ordered ~big_endian s = if big_endian then String.init (String.length s) (fun i -> s.[String.length s - 1 - i]) else s
let bytes_of_long ~big_endian size n = ordered ~big_endian (String.init size (fun i -> Char.chr (Int64.to_int (Int64.shift_right n (8 * i)) land 255)))

let long_of_bytes ~big_endian s =
  let n = String.fold_right (fun c n -> Int64.logor (Int64.shift_left n 8) (Int64.of_int (Char.code c))) (ordered ~big_endian s) 0L in
  let unused = 64 - (8 * String.length s) in
  Int64.shift_right (Int64.shift_left n unused) unused

(* The bytes of binary data as BSON has them: the old kind says its length twice. *)
let stored subtype data = if subtype = 2 then bytes_of_long ~big_endian:false 4 (Int64.of_int (String.length data)) ^ data else data
