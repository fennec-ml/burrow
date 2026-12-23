let spread ~first ~last n =
  let bytes = last - first + 1 in
  (* one byte that is followed by a second one makes 254 weights out of one *)
  let long = if n <= bytes then 0 else (n - bytes + 252) / 253 in
  let short = bytes - long in
  fun i -> if i < short then (first + i) lsl 8 else ((first + short + ((i - short) / 254)) lsl 8) lor (2 + ((i - short) mod 254))
