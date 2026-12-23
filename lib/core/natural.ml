(* In base 10⁴, the lowest digit first and no zeros at the top. The products of its digits fit the 32 bits of an int in
   JavaScript. *)
type t = int array

let base = 10_000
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
    let last = length - (4 * i) in
    let rec go at n = if at = last then n else go (at + 1) ((n * 10) + Char.code s.[at] - 48) in
    go (max 0 (last - 4)) 0
  in
  normal (Array.init ((length + 3) / 4) digit)

let to_string a =
  match Array.length a with
  | 0 -> "0"
  | n ->
    let top = string_of_int a.(n - 1) in
    let out = Bytes.make (String.length top + (4 * (n - 1))) '0' in
    Bytes.blit_string top 0 out 0 (String.length top);
    for i = 0 to n - 2 do
      let last = Bytes.length out - 1 - (4 * i) in
      let rec put at d = if d > 0 then (Bytes.set out at (Char.chr (48 + (d mod 10))); put (at - 1) (d / 10)) in
      put last a.(i)
    done;
    Bytes.unsafe_to_string out

let compare a b =
  let rec from i = if i < 0 then 0 else match Int.compare a.(i) b.(i) with 0 -> from (i - 1) | c -> c in
  match Int.compare (Array.length a) (Array.length b) with 0 -> from (Array.length a - 1) | c -> c

let add a b =
  let n = max (Array.length a) (Array.length b) in
  let out = Array.make (n + 1) 0 in
  let carry = ref 0 in
  for i = 0 to n do
    let d = digit a i + digit b i + !carry in
    out.(i) <- d mod base;
    carry := d / base
  done;
  normal out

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
  let rest = Array.append a [| 0 |] and out = Array.make (max 0 (Array.length a - n + 1)) 0 in
  let leading a i = (((float (digit a i) *. 1e4) +. float (digit a (i - 1))) *. 1e4) +. float (digit a (i - 2)) in
  for at = Array.length out - 1 downto 0 do
    (* from the leading digits, and never too small *)
    let q = int_of_float ((((float rest.(at + n) *. 1e12) +. leading rest (at + n - 1)) /. leading b (n - 1)) +. 1e-3) in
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
