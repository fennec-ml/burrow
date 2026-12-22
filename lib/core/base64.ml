let alphabet = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"

let encode s =
  let n = String.length s in
  let byte i = if i < n then Char.code (String.unsafe_get s i) else 0 in
  String.init ((n + 2) / 3 * 4) (fun i ->
      let at = i / 4 * 3 in
      if at + (i land 3) > n then '='
      else
        alphabet.[(match i land 3 with
                  | 0 -> byte at lsr 2
                  | 1 -> ((byte at land 3) lsl 4) lor (byte (at + 1) lsr 4)
                  | 2 -> ((byte (at + 1) land 15) lsl 2) lor (byte (at + 2) lsr 6)
                  | _ -> byte (at + 2) land 63)])

let value = function
  | 'A' .. 'Z' as c -> Char.code c - 65
  | 'a' .. 'z' as c -> Char.code c - 71
  | '0' .. '9' as c -> Char.code c + 4
  | '+' | '-' -> 62
  | '/' | '_' -> 63
  | _ -> -1

let decode s =
  let rec length n = if n > 0 && s.[n - 1] = '=' then length (n - 1) else n in
  let n = length (String.length s) in
  let v = Array.init n (fun i -> value s.[i]) in
  if n land 3 = 1 || Array.mem (-1) v then None
  else
    Some
      (String.init (n * 3 / 4) (fun i ->
           let at = i / 3 * 4 in
           Char.chr
             ((match i mod 3 with
              | 0 -> (v.(at) lsl 2) lor (v.(at + 1) lsr 4)
              | 1 -> (v.(at + 1) lsl 4) lor (v.(at + 2) lsr 2)
              | _ -> (v.(at + 2) lsl 6) lor v.(at + 3))
             land 255)))
