(* In a base of so many decimal digits, the lowest first and no zeros at the top. Two of its digits make a product that fits an
   int, which has 32 bits in JavaScript. *)
type t = int array

let width, base = if Sys.int_size > 32 then (9, 1_000_000_000) else (4, 10_000)
let zero = [||]
let is_zero a = Array.length a = 0
let digit a i = if i >= 0 && i < Array.length a then a.(i) else 0

let normal a =
  let rec used n = if n > 0 && a.(n - 1) = 0 then used (n - 1) else n in
  match used (Array.length a) with n when n = Array.length a -> a | n -> Array.sub a 0 n

let of_int n = normal [| n mod base; n / base mod base; n / base / base |]

let of_string s =
  let length = String.length s in
  let digit i =
    let last = length - (width * i) in
    let rec go at n = if at = last then n else go (at + 1) ((n * 10) + Char.code s.[at] - 48) in
    go (Int.max 0 (last - width)) 0
  in
  normal (Array.init ((length + width - 1) / width) digit)

let to_string a =
  let n = Array.length a in
  if n = 0 then "0"
  else
    let rec written d = if d < 10 then 1 else 1 + written (d / 10) in
    let size = written a.(n - 1) + (width * (n - 1)) in
    let out = Bytes.create size in
    let rec put first at d = if at >= first then begin Bytes.set out at (Char.unsafe_chr (48 + (d mod 10))); put first (at - 1) (d / 10) end in
    Array.iteri (fun i d -> let last = size - 1 - (width * i) in put (Int.max 0 (last - width + 1)) last d) a;
    Bytes.unsafe_to_string out

let compare a b =
  let rec from i = if i < 0 then 0 else match Int.compare a.(i) b.(i) with 0 -> from (i - 1) | c -> c in
  match Int.compare (Array.length a) (Array.length b) with 0 -> from (Array.length a - 1) | c -> c

let add a b =
  let n = Int.max (Array.length a) (Array.length b) in
  let out = Array.make n 0 in
  let carry = ref 0 in
  for i = 0 to n - 1 do
    let d = digit a i + digit b i + !carry in
    if d < base then begin out.(i) <- d; carry := 0 end else begin out.(i) <- d - base; carry := 1 end
  done;
  if !carry = 0 then out else Array.append out [| 1 |]

(* out − q·b·baseᵃᵗ, in place. What does not fit is left negative in the digit above. *)
let subtract out q b at =
  let n = Array.length b in
  let borrow = ref 0 in
  for i = 0 to n - 1 do
    let d = out.(at + i) - (q * b.(i)) - !borrow in
    let low = ((d mod base) + base) mod base in
    out.(at + i) <- low;
    borrow := (low - d) / base
  done;
  out.(at + n) <- out.(at + n) - !borrow

let sub a b =
  let out = Array.append a [| 0 |] in
  subtract out 1 (Array.append b (Array.make (Array.length a - Array.length b) 0)) 0;
  normal out

let mul a b =
  let n = Array.length b in
  let out = Array.make (Array.length a + n) 0 in
  Array.iteri
    (fun i d ->
      let carry = ref 0 in
      for j = 0 to n - 1 do
        let p = out.(i + j) + (d * b.(j)) + !carry in
        out.(i + j) <- p mod base;
        carry := p / base
      done;
      out.(i + n) <- !carry)
    a;
  normal out

let div a b =
  let n = Array.length b in
  let rest = Array.append a [| 0 |] and out = Array.make (Int.max 0 (Array.length a - n + 1)) 0 in
  let size = float base in
  let leading a i = (((float (digit a i) *. size) +. float (digit a (i - 1))) *. size) +. float (digit a (i - 2)) in
  let divisor = leading b (n - 1) in
  for at = Array.length out - 1 downto 0 do
    (* from the leading digits, and never too small *)
    let q = int_of_float ((((float rest.(at + n) *. (size ** 3.)) +. leading rest (at + n - 1)) /. divisor) +. 1e-3) in
    subtract rest q b at;
    out.(at) <- (if rest.(at + n) < 0 then (subtract rest (-1) b at; q - 1) else q)
  done;
  (normal out, normal rest)

let sqrt a =
  if is_zero a then a
  else
    (* Newton's way down, from just above the root of the leading digits *)
    let rec down x =
      let next = fst (div (add x (fst (div a x))) (of_int 2)) in
      if compare next x < 0 then down next else x
    in
    let half = (Array.length a - 1) / 2 in
    let top = (digit a ((2 * half) + 1) * base) + digit a (2 * half) in
    down (Array.append (Array.make half 0) (of_int (int_of_float (Float.sqrt (float (top + 1))) + 1)))
