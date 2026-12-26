open Unfused

type t = { x : float; y : float; z : float }

let earth = 6378100. (* MongoDB's, in metres *)
let same (a : t) (b : t) = a.x = b.x && a.y = b.y && a.z = b.z

let dot a b = add (products a.x b.x a.y b.y) a.z b.z
let cross a b =
  let x = products a.y b.z (-.a.z) b.y and y = products a.z b.x (-.a.x) b.z and z = products a.x b.y (-.a.y) b.x in
  { x; y; z }
let plus a b = { x = a.x +. b.x; y = a.y +. b.y; z = a.z +. b.z }
let minus a b = { x = a.x -. b.x; y = a.y -. b.y; z = a.z -. b.z }
let times k a = { x = k *. a.x; y = k *. a.y; z = k *. a.z }
let length a = sqrt (dot a a)
let unit a = let l = length a in if l > 0. then times (1. /. l) a else a
let is_on lng lat = Float.abs lng <= 180. && Float.abs lat <= 90.

let point lng lat =
  let degree = Float.pi /. 180. in
  let lng = lng *. degree and lat = lat *. degree in
  let c = Sine.cos lat in
  { x = c *. Sine.cos lng; y = c *. Sine.sin lng; z = Sine.sin lat }

(* nothing of the system is in these *)
let%fixture numbers () =
  let seed = ref 1 in
  fun least most ->
    seed := ((!seed * 1103515245) + 12345) land 0x3fffffff;
    least +. ((most -. least) *. float_of_int !seed /. 0x1p30)

let%fixture digest parts = Digest.to_hex (Digest.string (String.concat " " parts))
let%fixture bits x = Int64.to_string (Int64.bits_of_float x)
let%fixture equal what expected got = Hunt_unit.check_eq what ~show:Fun.id ~expected ~got

let%test_unit "sines" =
  let number = numbers () in
  let angles = List.init 73 (fun n -> float_of_int ((5 * n) - 180)) @ List.init 20_000 (fun _ -> number (-180.) 180.) in
  (* no farther than one step from what the system says *)
  let is_next x y = Float.abs (x -. y) <= Float.succ (Float.abs y) -. Float.abs y in
  let of_ degrees =
    let p = point degrees 0. and angle = degrees *. (Float.pi /. 180.) in
    if not (is_next p.x (cos angle) && is_next p.y (sin angle)) then Hunt_unit.fail (Printf.sprintf "of %h degrees" degrees);
    [ bits p.x; bits p.y ]
  in
  equal "all of them" "7d7c243995ddeeb4475c5c91f22862fd" (digest (List.concat_map of_ angles))

(* ---- distances, to the last digit as MongoDB has them -------------------------------------------------------- *)

let chord a b = let d = minus a b in dot d d
let angle a b = Float.atan2 (length (cross a b)) (dot a b)
let chord_of angle = if angle >= Float.pi then 4. else let s = 2. *. Sine.sin (0.5 *. angle) in s *. s

(* ---- circles that have all of something ---------------------------------------------------------------------- *)

type circle = { middle : t; cosine : float }

let everywhere = { middle = { x = 0.; y = 0.; z = 1. }; cosine = -2. }

(* The way between two points is in a circle that both are in, if that is less than half of the earth. It is a little wider here: for
   all that is rounded, and for the square that a point is in. *)
let around points =
  let middle = unit (Array.fold_left plus { x = 0.; y = 0.; z = 0. } points) in
  let least = Array.fold_left (fun least p -> let c = dot middle p in if c < least then c else least) 1. points in
  let cosine = add (least -. 1e-14) (-4e-9) (sqrt (add 1. least (-.least))) in
  if least < 0.01 then everywhere else { middle; cosine }

let is_in c p = dot c.middle p >= c.cosine

let are_apart a b =
  let sine c = sqrt (add 1. c.cosine (-.c.cosine)) in
  a.cosine > 0. && b.cosine > 0. && dot a.middle b.middle < products a.cosine b.cosine (-.sine a) (sine b)

(* ---- arcs ------------------------------------------------------------------------------------------------------ *)

(* What [a] and [b] have in common is taken away before anything is multiplied, and what they are to opposite ends of the earth as
   well, so that very short and very long arcs are as exact as others. *)
let across a b = cross (plus a b) (minus b a)

(* The foot of the plumb line on the great circle, if that is between the two, and else the nearer one of them. *)
let nearest p a b =
  let n = across a b in
  let foot = minus p (times (dot p n /. dot n n) n) in
  if dot (cross foot n) a > 0. && dot (cross n foot) b > 0. then unit foot else if chord p a <= chord p b then a else b
