open Unfused

(* The sums of the series x - x³/3! + x⁵/5! … and 1 - x²/2! + x⁴/4! … up to where a double has no more digits, for an eighth of a turn at most. The
   [rest] is what [x] had no room for. *)

let[@inline] sine x rest =
  let z = x *. x in
  let sum = add (-1. /. 1307674368000.) z (1. /. 355687428096000.) in
  let sum = add (-1. /. 39916800.) z (add (1. /. 6227020800.) z sum) in
  let sum = add (-1. /. 6.) z (add (1. /. 120.) z (add (-1. /. 5040.) z (add (1. /. 362880.) z sum))) in
  x +. products (x *. z) sum rest (add 1. (-0.5) z)

let[@inline] cosine x rest =
  let z = x *. x in
  let sum = add (1. /. 479001600.) z (add (-1. /. 87178291200.) z (1. /. 20922789888000.)) in
  let sum = add (1. /. 24.) z (add (-1. /. 720.) z (add (1. /. 40320.) z (add (-1. /. 3628800.) z sum))) in
  let half = 0.5 *. z in
  let most = 1. -. half in
  most +. (1. -. most -. half +. products (z *. z) sum (-.x) rest)

(* A quarter of a turn has three parts. The first two are so short that some of them are exact. *)
let after quarters x =
  let whole = 0x1.8p52 in
  let n = add whole x (2. /. Float.pi) -. whole in
  let most = add x (-.n) 0x1.921fb544p+0 and second = n *. 0x1.0b4611a6p-34 in
  let left = most -. second in
  let third = add (-.(most -. left -. second)) n 0x1.3198a2e037073p-69 in
  let high = left -. third in
  let low = left -. high -. third in
  let quarters = quarters + int_of_float n in
  let v = if quarters land 1 = 0 then sine high low else cosine high low in
  if quarters land 2 = 0 then v else -.v

let sin x = after 0 x
let cos x = after 1 x
