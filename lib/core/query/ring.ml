open Globe

type t = { points : Globe.t array; holds_pole : bool; middle : Globe.t; reach : float }

let next points i = points.(if i + 1 = Array.length points then 0 else i + 1)

let rec of_edge ?(i = 0) rings k =
  match rings with
  | { points; _ } :: rest when k >= Array.length points -> of_edge ~i:(i + 1) rest (k - Array.length points)
  | ring :: _ -> (i, ring, k)
  | [] -> invalid_arg "Ring.of_edge"

(* ---- what is inside ------------------------------------------------------------------------------------------

   The way from a pole to a point crosses the ring an odd number of times if one of the two is inside and the other is not.
   The pole is one that hardly anybody asks for, and the same as S2's: that shows where a point is on the ring. *)

let pole = { x = 0.00456762077230; y = 0.99947476613078; z = 0.03208315302933 }

let is_odd points p =
  let n = Array.length points in
  let odd = ref false and from = ref (n - 1) and left = ref (Side.of_way pole p points.(n - 1)) in
  for until = 0 to n - 1 do
    let right = Side.of_way pole p points.(until) in
    (if !left <> right || right = 0 then
       let c = points.(!from) and d = points.(until) in
       let crossing = Side.crossing pole p c d in
       if crossing > 0 || (crossing = 0 && Side.turns_past pole p c d) then odd := not !odd);
    from := until;
    left := right
  done;
  !odd

let holds t p = dot t.middle p >= t.reach && t.holds_pole <> is_odd t.points p

(* ---- its smaller side ---------------------------------------------------------------------------------------- *)

(* On the way around it one turns to the left by a whole turn, less the area that is on the left. So the turns are more to the left
   than to the right if that is less than half of the earth. If both sides are half of it, both will do. *)
let is_left_smaller points =
  let turn a b c = let by = angle (Side.upright a b) (Side.upright b c) in if Side.of_way a b c > 0 then by else -.by in
  let turns = ref 0. in
  Array.iteri (fun i b -> turns := !turns +. turn points.(if i = 0 then Array.length points - 1 else i - 1) b (next points i)) points;
  !turns >= -1e-14

let make points =
  let a = points.(0) and b = points.(1) and c = points.(2) in
  let middle = unit (Array.fold_left plus { x = 0.; y = 0.; z = 0. } points) in
  let least = Array.fold_left (fun least p -> Float.min least (dot middle p)) 1. points in
  (* a corner is inside if one who looks from it to its north, and turns to the left, sees the way out before the way in *)
  let holds_pole = Side.(in_order (north b) a c ~around:b) <> is_odd points b in
  (* A ring that goes no farther from its middle than a quarter of the way around the earth has the other end of it outside, and
     the pole is as good as that if it is as far away. *)
  let is_near = least > 0.01 in
  let is_small =
    if not is_near then is_left_smaller points
    else if dot middle pole < least then not holds_pole
    else holds_pole = is_odd points (times (-1.) middle)
  in
  let reach = if is_near then least -. 1e-8 else -2. in
  if is_small then { points; holds_pole; middle; reach }
  else let n = Array.length points in { points = Array.init n (fun i -> points.(n - 1 - i)); holds_pole = not holds_pole; middle; reach }

(* ---- where two of them touch --------------------------------------------------------------------------------- *)

let crossing = 1
let holding = 2
let held = 4
let apart = 8
let equal = 16

(* They come to a corner that both have from [a] and [b], and go on to [a'] and [b']. *)
let at_corner a a' b b' ~around =
  let in_order = Side.in_order ~around in
  if same a b && same a' b' then equal
  else if in_order a a' b' then if in_order b' b a then holding else if same a' b' then held else crossing
  else if in_order a b b' then held
  else if in_order a b a' then apart
  else crossing

let touch a k b l =
  let after points i = if i + 1 = Array.length points then 0 else i + 1 in
  let k' = after a.points k and l' = after b.points l in
  let p = a.points.(k) and p' = a.points.(k') and q = b.points.(l) and q' = b.points.(l') in
  match Side.crossing p p' q q' with
  | 1 -> crossing
  | 0 when same p' q' -> at_corner p a.points.(after a.points k') q b.points.(after b.points l') ~around:p'
  | _ -> 0

let turned touches =
  let bit from until = if touches land from <> 0 then until else 0 in
  touches land lnot (holding lor held) lor bit holding held lor bit held holding

type place = Inside | Outside | Across

let place touches a b =
  let has bits = touches land bits = bits in
  if has crossing || has (holding lor held) then Across
  else if has apart || has held then Outside
  else if (touches <> 0 && Array.exists (same b.points.(0)) a.points) || holds a b.points.(0) then Inside
  else Outside
