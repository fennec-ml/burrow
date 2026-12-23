open Decimal

(* 34 digits are wanted, and some get lost on the way *)
let precision = 60
let ( +: ) = add ~precision
let ( -: ) a b = a +: neg b
let ( *: ) = mul ~precision
let ( /: ) = div ~precision
let ( <: ) a b = compare a b < 0
let root = sqrt ~precision
let number ?(exp = 0) n = make ~neg:(n < 0) ~digits:(string_of_int (abs n)) ~exp ()
let one = number 1 and two = number 2
let tenth = number 1 ~exp:(-1)
let far = number 1 ~exp:30
let infinity = div one zero and nan = div zero zero

let is a b = compare a b = 0
let is_negative = function Finite { neg; _ } | Infinity { neg } -> neg | Nan -> false
let size d = if is_negative d then neg d else d
let shifted ?precision n = function Finite { neg; digits; exp } -> make ?precision ~neg ~digits ~exp:(exp + n) () | d -> d

(* a result as MongoDB gives it: all 34 digits, also the zeros at the end, and nothing with the smallest exponent *)
let finish = function
  | Finite { neg; digits = "0"; _ } -> make ~neg ~digits:"0" ~exp:(-6176) ()
  | Finite { neg; digits; exp } ->
    let short = max 0 (34 - String.length digits) in
    make ~neg ~digits:(digits ^ String.make short '0') ~exp:(exp - short) ()
  | d -> d

(* A function that is known from what it is above zero. Of a zero it leaves all but the exponent. *)
let odd ?(lower = 0) f x = if is x zero then shifted (-lower) x else if is_negative x then neg (f (neg x)) else f x

(* ---- constants --------------------------------------------------------------- *)

(* The sum of the 1 / (n kⁿ) for the odd n: the inverse hyperbolic tangent of 1/k, and with alternating signs its inverse
   tangent. *)
let inverse ?(precision = precision) ~alternating k =
  let by n a = fst (Natural.div a (Natural.of_int n)) in
  let rec go power n sum =
    if Natural.is_zero power then sum
    else
      let () = Pace.step () and term = by n power in
      go (by (k * k) power) (n + 2) (if alternating && n land 2 <> 0 then Natural.sub sum term else Natural.add sum term)
  in
  let sum = go (by k (Natural.of_string ("1" ^ String.make precision '0'))) 1 Natural.zero in
  make ~precision ~neg:false ~digits:(Natural.to_string sum) ~exp:(-precision) ()

let pi ?(precision = precision) () =
  let part k of_ = mul ~precision (number k) (inverse ~precision ~alternating:true of_) in
  add ~precision (part 16 5) (part (-4) 239)

let ln2 () = two *: inverse ~alternating:false 3
let ln10 () = (number 3 *: ln2 ()) +: (two *: inverse ~alternating:false 9)

(* ---- series --------------------------------------------------------------------- *)

(* until a term no longer counts *)
let rec series next share sum term n =
  let term = next term n in
  let more = sum +: share term n in
  if compare more sum = 0 then sum else series next share more term (n + 2)

let square ~alternating x = if alternating then neg (x *: x) else x *: x

(* x + x³/3! + x⁵/5! …, or from 1 the even powers *)
let factorials ~alternating x first n =
  let square = square ~alternating x in
  series (fun term n -> term *: square /: number (n * (n + 1))) (fun term _ -> term) first first n

(* x + x³/3 + x⁵/5 …, for a small x *)
let odds ~alternating x =
  let square = square ~alternating x in
  series (fun term _ -> term *: square) (fun term n -> term /: number (n + 1)) x x 2

(* ---- powers ------------------------------------------------------------------------ *)

let power_of_e = function
  | Finite _ as x -> (
    let ln10 = ln10 () in
    let tens = rescale `Even ~places:0 (x /: ln10) in
    match to_int64 tens with
    | Some n when Int64.abs n < 10_000L ->
      let rest = x -: (tens *: ln10) in
      let sinh = factorials ~alternating:false rest rest 2 in
      shifted ~precision (Int64.to_int n) (sinh +: root (one +: (sinh *: sinh)))
    | _ -> if is_negative x then zero else infinity)
  | Infinity { neg = true } -> zero
  | x -> x

let natural_log = function
  | Finite { digits = "0"; _ } -> neg infinity
  | Finite { digits; exp; _ } ->
    (* m × 10ᵏ, with an m near 1 and brought nearer by a few doublings *)
    let k = exp + String.length digits - if digits < "32" then 1 else 0 in
    let rec near m doublings =
      if m <: number 7 ~exp:(-1) then near (m *: two) (doublings + 1)
      else if number 142 ~exp:(-2) <: m then near (m /: two) (doublings - 1)
      else (m, doublings)
    in
    let m, doublings = near (make ~neg:false ~digits ~exp:(exp - k) ()) 0 in
    let near_one = two *: odds ~alternating:false ((m -: one) /: (m +: one)) in
    if k = 0 && doublings = 0 then near_one else near_one +: (number k *: ln10 ()) -: (number doublings *: ln2 ())
  | x -> x

let exp = function
  | Infinity { neg = true } -> zero
  | x -> ( match finish (power_of_e x) with e when is e one -> one | e -> e)

let log_of x = if is x one then zero else finish (natural_log x)
let ln = log_of

let log10 = function
  | Finite { digits; exp; _ } when digits.[0] = '1' && String.for_all (fun c -> c = '0') (String.sub digits 1 (String.length digits - 1)) ->
    number (exp + String.length digits - 1)
  | x -> finish (natural_log x /: ln10 ())

let sigmoid x = div one (add one (exp (neg x)))

let pow x y =
  let is_whole = match y with Finite _ -> is (rescale `Down ~places:0 y) y | _ -> true in
  let is_odd = is_whole && is (rem (size y) two) one in
  let base = size x in
  let result =
    if is y zero || is x one then one
    else
      match (base, y) with
      | Nan, _ | _, Nan -> nan
      | _, Infinity { neg } -> if is base one then one else if one <: base = neg then zero else infinity
      | Finite _, _ when is_negative x && (not is_whole) && not (is x zero) -> nan
      | _ -> power_of_e (y *: natural_log base)
  in
  match (x, finish result) with
  (* also of a negative number, as in MongoDB *)
  | Finite _, (Infinity _ as too_large) -> too_large
  | _, result -> if is_negative x && is_odd && not (is result zero) then neg result else result

(* ---- trigonometry --------------------------------------------------------------------- *)

(* What is left of [x] after quarter turns, and how many they were. As many more digits of π are needed as [x] is large, and
   as many as it can be near to a quarter turn. *)
let turned x =
  let size = match x with Finite { digits; exp; _ } -> max 0 (exp + String.length digits) | _ -> 0 in
  let precision = precision + 40 + size in
  let pi = pi ~precision () in
  let rest = rem x (mul ~precision two pi) and quarter = div ~precision pi two in
  let quarters = rescale `Even ~places:0 (rest /: quarter) in
  (add ~precision rest (neg (mul ~precision quarters quarter)), match to_int64 quarters with Some n -> Int64.to_int n | None -> 0)

let sine rest = factorials ~alternating:true rest rest 2
let cosine rest = factorials ~alternating:true rest one 1

let circular quarters rest =
  match quarters land 3 with 0 -> sine rest | 1 -> cosine rest | 2 -> neg (sine rest) | _ -> neg (cosine rest)

let sin = odd (fun x -> let rest, quarters = turned x in finish (circular quarters rest))
let cos x = let rest, quarters = turned x in finish (circular (quarters + 1) rest)
let tan = odd ~lower:40 (fun x -> let rest, quarters = turned x in finish (circular quarters rest /: circular (quarters + 1) rest))
let quarter_turn () = pi () /: two

let rec arc_tangent x =
  if one <: x then quarter_turn () -: arc_tangent (one /: x)
  else if tenth <: x then two *: arc_tangent (x /: (one +: root (one +: (x *: x))))
  else odds ~alternating:true x

let atan = odd (fun x -> finish (arc_tangent x))
let asin = odd ~lower:40 (fun x -> finish (arc_tangent (x /: root ((one -: x) *: (one +: x)))))
let acos x = finish (two *: arc_tangent (root ((one -: x) /: (one +: x))))

let atan2 y x =
  let angle =
    match (y, x) with
    | Infinity _, Infinity _ -> arc_tangent one
    | Finite { digits = "0"; _ }, Finite _ -> zero
    | _ -> arc_tangent (size y /: size x)
  in
  let angle = if is_negative x then pi () -: angle else angle in
  finish (if is_negative y then neg angle else angle)

(* ---- hyperbolic functions ---------------------------------------------------------------- *)

let sinh_of x = if x <: one then factorials ~alternating:false x x 2 else (power_of_e x -: power_of_e (neg x)) /: two
let cosh_of x = (power_of_e x +: power_of_e (neg x)) /: two
let sinh = odd ~lower:40 (fun x -> finish (sinh_of x))
let cosh x = finish (cosh_of x)
let tanh = odd (fun x -> if number 50 <: x then one else finish (sinh_of x /: cosh_of x))
let large x = finish (natural_log x +: ln2 ())

let asinh =
  odd ~lower:9999 (fun x ->
      let hypotenuse = root (one +: (x *: x)) in
      if x <: tenth then finish (odds ~alternating:false (x /: hypotenuse)) else if far <: x then large x else log_of (x +: hypotenuse))

let acosh x = if far <: x then large x else log_of (x +: root ((x -: one) *: (x +: one)))
let atanh = odd ~lower:9999 (fun x -> finish (if x <: tenth then odds ~alternating:false x else natural_log ((one +: x) /: (one -: x)) /: two))
