let rec add buffer n =
  if n < 128 then Buffer.add_char buffer (Char.unsafe_chr n)
  else begin
    Buffer.add_char buffer (Char.unsafe_chr (n land 127 lor 128));
    add buffer (n lsr 7)
  end

let add_string buffer s =
  add buffer (String.length s);
  Buffer.add_string buffer s

let malformed () = raise (Codec.Malformed "a text index that has lost something")

(* None has more than 49 bits, so that some thousands of them can be added without a thought. *)
let last_shift = 42

type reader = { text : string; mutable at : int }

let rec go_on reader shift n =
  if reader.at >= String.length reader.text || shift > last_shift then malformed ();
  let byte = Char.code (String.unsafe_get reader.text reader.at) in
  reader.at <- reader.at + 1;
  let n = n lor ((byte land 127) lsl shift) in
  if byte < 128 then n else go_on reader (shift + 7) n

(* nearly all are one byte *)
let[@inline] read reader =
  let at = reader.at in
  if at < String.length reader.text && String.unsafe_get reader.text at < '\128' then begin
    reader.at <- at + 1;
    Char.code (String.unsafe_get reader.text at)
  end
  else go_on reader 0 0

let read_string reader =
  let length = read reader in
  if length > String.length reader.text - reader.at then malformed ();
  let s = String.sub reader.text reader.at length in
  reader.at <- reader.at + length;
  s
