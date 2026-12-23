let largest = 16 * 1024 * 1024
let deepest = 180
let check_length n = if n > largest then Refused.refuse 10334 "object too large: %d bytes" n
let check doc = check_length (Codec.length ~deepest doc)

let encode doc =
  let s = Codec.encode ~deepest doc in
  check_length (String.length s);
  s
