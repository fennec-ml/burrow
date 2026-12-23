let rec add buffer n =
  if n < 128 then Buffer.add_char buffer (Char.unsafe_chr n)
  else begin
    Buffer.add_char buffer (Char.unsafe_chr (n land 127 lor 128));
    add buffer (n lsr 7)
  end

let add_string buffer s =
  add buffer (String.length s);
  Buffer.add_string buffer s

type reader = { text : string; mutable at : int }

let read reader =
  let rec go shift n =
    let byte = Char.code reader.text.[reader.at] in
    reader.at <- reader.at + 1;
    let n = n lor ((byte land 127) lsl shift) in
    if byte < 128 then n else go (shift + 7) n
  in
  go 0 0

let read_string reader =
  let length = read reader in
  let s = String.sub reader.text reader.at length in
  reader.at <- reader.at + length;
  s
