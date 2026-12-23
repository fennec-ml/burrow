let size = 64

(* Nearly each pair of small letters has a bit of its own. *)
let next_to a b = ((a * 31) + b) land ((8 * size) - 1)
let at_beginning a b = ((a * 57) + (b * 7) + 201) land ((8 * size) - 1)
let at_end a b = ((a * 41) + (b * 11) + 77) land ((8 * size) - 1)

(* what separates the stem from the form in a key *)
let is_letter byte = byte > 2

(* ---- a page ------------------------------------------------------------------------------------------------------- *)

type set = Bytes.t

let empty () = Bytes.make size '\000'
let clear set = Bytes.fill set 0 size '\000'
let to_string = Bytes.to_string
let put set place = Bytes.set_uint8 set (place / 8) (Bytes.get_uint8 set (place / 8) lor (1 lsl (place land 7)))
let mem set place = String.get_uint8 set (place / 8) land (1 lsl (place land 7)) <> 0

(* Nothing is left of a word that is only an accent, and so there may be none. *)
let rec letter_before key at =
  if at <= 0 then 0
  else
    let byte = String.get_uint8 key (at - 1) in
    if is_letter byte then byte else letter_before key (at - 1)

let add set key ~from =
  let last = ref (letter_before key from) in
  for at = from to String.length key - 1 do
    let byte = String.get_uint8 key at in
    if is_letter byte then begin
      if !last > 0 then put set (next_to !last byte);
      last := byte
    end
    else if byte = 2 && at + 2 < String.length key then put set (at_beginning (String.get_uint8 key (at + 1)) (String.get_uint8 key (at + 2)))
  done;
  let before_end = String.length key - if is_letter (String.get_uint8 key (String.length key - 1)) then 1 else 3 in
  put set (at_end (letter_before key before_end) !last)

(* ---- a need ----------------------------------------------------------------------------------------------------------- *)

type t = { inside : int list; beginning : int option }

let of_text ?(is_first = false) ?(is_last = false) text =
  let byte = String.get_uint8 text and length = String.length text in
  let inside = List.init (Int.max 0 (length - 1)) (fun at -> next_to (byte at) (byte (at + 1))) in
  { inside = (if is_last && length > 1 then at_end (byte (length - 2)) (byte (length - 1)) :: inside else inside);
    beginning = (if is_first && length > 1 then Some (at_beginning (byte 0) (byte 1)) else None) }

let may_be_in { inside; _ } page = List.for_all (mem page) inside
let may_begin_otherwise { beginning; _ } page = match beginning with Some place -> mem page place | None -> true
