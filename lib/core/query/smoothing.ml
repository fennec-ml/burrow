(* Decimals take long, and mostly nobody sees them: the mean is given out as a double. So it is kept in two doubles, of which the second is what the first one leaves
   out, with how far at most that is from the decimal. Where both ends of that round to the same double, it is this one. Where not, all numbers come once more, and
   from then on in decimals. *)
type about = { mutable high : float; mutable low : float; mutable off : float; mutable scale : float }
type kept = About of about | Exactly of { mutable mean : Decimal.t option; mutable decimals : bool }

(* a factor in two doubles *)
type factor = { first : float; second : float }
type t = { alpha : Decimal.t; rest : Decimal.t; by : factor; by_rest : factor; mutable kept : kept; mutable numbers : Bson.t list }

let factor d =
  let first = Decimal.to_float d in
  { first; second = Decimal.(to_float (add ~precision:60 d (neg (of_float ~digits:60 first)))) }

let make ~alpha =
  let rest = Decimal.(add (of_int64 1L) (neg alpha)) in
  let by = factor alpha and by_rest = factor rest in
  let kept = if by.first > 1e-100 && by_rest.first > 1e-30 then About { high = 0.; low = 0.; off = 0.; scale = 1. } else Exactly { mean = None; decimals = false } in
  { alpha; rest; by; by_rest; kept; numbers = [] }

(* ---- in decimals ---------------------------------------------------------------------------------------- *)

let next t mean x = match mean with None -> x | Some mean -> Decimal.(add (mul x t.alpha) (mul mean t.rest))
let is_decimal = function Bson.Decimal128 _ -> true | _ -> false

let exactly t =
  let numbers = List.rev t.numbers in
  t.numbers <- [];
  let mean = List.fold_left (fun mean v -> Some (next t mean (Num.to_decimal v))) None numbers in
  t.kept <- Exactly { mean; decimals = List.exists is_decimal numbers };
  Option.fold ~none:Bson.Null ~some:(fun mean -> if List.exists is_decimal numbers then Num.of_decimal mean else Float (Decimal.to_float mean)) mean

(* ---- in doubles -------------------------------------------------------------------------------------------- *)

(* What rounding took from a product. A product that is used twice stays one step of its own: see [Unfused]. *)
let[@inline] left_of a b product = Float.fma a b (-.product)

(* A double stands for the decimal of fifteen digits that is the nearest: the one by which it has so many before the point. All powers of ten up to this one are
   exact. 0 if there is none, for a number that is very large or small. *)
let rec scale_of x scale =
  let size = Float.abs (x *. scale) in
  if size >= 1e15 then if scale > 1. then scale_of x (scale /. 10.) else 0. else if size >= 1e14 || x = 0. then scale else if scale < 1e22 then scale_of x (10. *. scale) else 0.

(* These digits as a number, or no number if the double lies in the middle of two. *)
let digits_of x scale =
  let product = x *. scale in
  let whole = Float.round product in
  let left = product -. whole +. left_of x scale product in
  let size = Float.abs left in
  if size < 0.5 then whole else if size > 0.5 then whole +. Float.copy_sign 1. left else Float.nan

(* a part of what the mean and the number come to, beyond which nothing is lost in one step *)
let lost = 0x1p-98

(* False if it is not sure which double comes of it. *)
let step a ~is_first ~by ~by_rest digits scale =
  let x = digits /. scale in
  let product = x *. scale in
  let behind = (digits -. product -. left_of x scale product) /. scale in
  if is_first then begin
    a.high <- x;
    a.low <- behind;
    a.off <- lost *. Float.abs x
  end
  else begin
    let p = x *. by.first and q = a.high *. by_rest.first in
    let p2 = left_of x by.first p +. (x *. by.second) +. (behind *. by.first) and q2 = left_of a.high by_rest.first q +. (a.high *. by_rest.second) +. (a.low *. by_rest.first) in
    let sum = p +. q in
    let of_q = sum -. p in
    let low = p -. (sum -. of_q) +. (q -. of_q) +. (p2 +. q2) in
    let high = sum +. low in
    a.off <- (a.off *. by_rest.first *. 1.001) +. (lost *. (Float.abs p +. Float.abs q));
    a.low <- low -. (high -. sum);
    a.high <- high
  end;
  (* what is left out of a number that is very small has no digits any more *)
  (a.high = 0. || Float.abs a.high > 1e-200) && a.high +. (a.low +. a.off) = a.high && a.high +. (a.low -. a.off) = a.high

let add t (v : Bson.t) : Bson.t =
  match t.kept with
  | Exactly e ->
    let mean = next t e.mean (Num.to_decimal v) in
    e.mean <- Some mean;
    if is_decimal v then e.decimals <- true;
    if e.decimals then Num.of_decimal mean else Float (Decimal.to_float mean)
  | About a ->
    let is_first = List.is_empty t.numbers in
    t.numbers <- v :: t.numbers;
    let x = match v with Float x -> x | Int n when Bson.is_int32 n -> float_of_int n | _ -> Float.nan in
    let scale = if Float.is_finite x && (x <> 0. || not (Float.sign_bit x)) then scale_of x a.scale else 0. in
    let digits = if scale > 0. then digits_of x scale else Float.nan in
    if (not (Float.is_nan digits)) && step a ~is_first ~by:t.by ~by_rest:t.by_rest digits scale then begin
      (* the others will be about as large *)
      a.scale <- scale;
      Float a.high
    end
    else exactly t

(* as MongoDB does it *)
let%fixture in_decimals alpha numbers =
  let rest = Decimal.(add (of_int64 1L) (neg alpha)) in
  let next (mean, decimals) v =
    let x = Num.to_decimal v and decimals = decimals || match v with Bson.Decimal128 _ -> true | _ -> false in
    let mean = match mean with None -> x | Some mean -> Decimal.(add (mul x alpha) (mul mean rest)) in
    let shown : Bson.t = if decimals then Num.of_decimal mean else Float (Decimal.to_float mean) in
    ((Some mean, decimals), shown)
  in
  snd (List.fold_left_map next (None, false) numbers)

let%fixture pick l = List.nth l (Random.int (List.length l))
let%fixture decimal s = Option.get (Decimal.of_string s)
let%fixture bits : Bson.t -> string = function Float f -> Printf.sprintf "%h %Lx" f (Int64.bits_of_float f) | v -> Bson.to_string v

let%fixture same alpha numbers =
  let mean = make ~alpha in
  let got = List.map (add mean) numbers in
  let what () = Printf.sprintf "%s of %s" (Decimal.to_string alpha) (String.concat " " (List.map bits numbers)) in
  List.iter2 (fun expected got -> if bits expected <> bits got then Hunt_unit.fail (Printf.sprintf "%s: %s, and not %s" (what ()) (bits got) (bits expected))) (in_decimals alpha numbers) got

let%test_unit "whatever the numbers are [budget 300ms: numbers by chance]" =
  Random.init 3;
  let edges = [ 0.; -0.; 1e15; 999999999999999.5; 99999999999999.95; 1e14; 5e-324; 1e300; 1e-8; 1e-9; 0.1; 1. /. 3.; infinity; nan; 4503599627370497.; 562949953421312.25; 0.5; 2.5 ] in
  let kinds : (unit -> Bson.t) list =
    [ (fun () -> Float (float_of_int (Random.int 100_000 - 50_000) /. 100.));
      (fun () -> Float (Random.float 100. -. 50.));
      (fun () -> Float (Float.ldexp (Random.float 2. -. 1.) (Random.int 60 - 30)));
      (fun () -> Int (Random.int 2000 - 1000));
      (fun () -> Float 20.5);
      (fun () -> Float (float_of_int (Random.int 64) /. 16.)) ]
  in
  let rare : (unit -> Bson.t) list = [ (fun () -> Float (pick edges)); (fun () -> Int64 (Random.int64 Int64.max_int)); (fun () -> Decimal128 "1.1"); (fun () -> Int 0x7fffffffffff) ] in
  for _ = 1 to 600 do
    let alpha = match Random.int 3 with 0 -> decimal (pick [ "0.5"; "0.25"; "0.1"; "0.999999"; "1E-120"; "0.3333333333333333333333333333333333" ]) | 1 -> Decimal.of_float (Random.float 1. +. 1e-9) | _ -> Decimal.(div (of_int64 2L) (of_int64 (Int64.of_int (2 + Random.int 50)))) in
    let kind = pick kinds and seldom = pick [ 0; 0; 0; 20; 3 ] in
    same alpha (List.init (1 + Random.int 60) (fun _ -> if seldom > 0 && Random.int seldom = 0 then pick rare () else if Random.int 9 = 0 then pick kinds () else kind ()))
  done

(* Half of the last bit of a double cannot be told from less than that, and then the decimals say it. *)
let%test_unit "in the middle of two doubles" =
  let near = 4503599627370497. in
  same (decimal "0.5") [ Float 1.; Float 1.0000000000000002; Float 1. ];
  List.iter (fun n -> same (decimal "0.5") [ Int n; Int (n + 1); Int n; Int 3 ]) [ 1; 0x7ffffffe; 8191 ];
  same (decimal "0.5") [ Float (near /. 8.); Float ((near /. 8.) +. 0.125); Float 1. ];
  same (decimal "0.25") (List.init 200 (fun k -> Bson.Float (Float.ldexp 1. (k mod 50))))

let%test_unit "it goes to nothing" = List.iter (fun x -> same (decimal "0.7") (Bson.Float x :: List.init 700 (fun _ -> Bson.Float 0.))) [ 1.1; 1e-7; -123456789012345. ]
