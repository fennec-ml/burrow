type t = Point of Globe.t | Line of Globe.t array | Polygon of Globe.t array list

let next ring i = ring.(if i + 1 = Array.length ring then 0 else i + 1)

(* ---- which side of a ring is inside: the smaller one ----------------------------------------------

   The ring is cut into triangles from its first corner. The tangent of half the angle that such a triangle has on the sphere,
   as the area of one is measured, is a quotient. To add angles is to multiply complex numbers that point there, and all
   that is asked of the sum is the half of the circle that it ends in. *)
let is_left_smaller ring =
  let o = ring.(0) in
  let re = ref 1. and im = ref 0. in
  for i = 1 to Array.length ring - 2 do
    let a = ring.(i) and b = ring.(i + 1) in
    let y = Globe.(dot o (cross (minus a o) (minus b o))) and x = 1. +. Globe.dot o a +. Globe.dot a b +. Globe.dot b o in
    let scale = 1. /. (Float.abs x +. Float.abs y +. Float.min_float) in
    let r = scale *. ((!re *. x) -. (!im *. y)) and i = scale *. ((!re *. y) +. (!im *. x)) in
    re := r;
    im := i
  done;
  !im >= 0.

let reversed ring = let n = Array.length ring in Array.init n (fun i -> ring.(n - 1 - i))

let polygon ?(as_drawn = false) rings =
  let turned i ring = if is_left_smaller ring = (i = 0) then ring else reversed ring in
  Polygon (if as_drawn then rings else List.mapi turned rings)

(* ---- what is inside ---------------------------------------------------------------------------------- *)

(* The middle of a ring, and the cosine of how far the farthest corner is from there. *)
let cap ring =
  let middle = Globe.(unit (Array.fold_left plus { x = 0.; y = 0.; z = 0. } ring)) in
  (middle, Array.fold_left (fun least p -> Float.min least (Globe.dot middle p)) 1. ring)

(* Where a way from [p] to the border can end: at an edge, whether that is come to from the left, and a point of it. [p] is not on the
   line of the edge, for the way would run along it, nor opposite to the point, for then any way leads there. It is not the middle
   either: maps have many lines through the middles of others. *)
let rec destination outer p edge =
  let a = outer.(edge) and b = next outer edge in
  let m = Globe.(unit (plus a (times 0.4142 (minus b a)))) and across = Globe.across a b in
  let left = Globe.dot across p in
  if (left *. left > 1e-24 *. Globe.dot across across && Globe.dot p m > -0.999) || edge + 1 = Array.length outer then (edge, left > 0., m)
  else destination outer p (edge + 1)

(* Every other edge that the way crosses changes whether it is inside or outside. *)
let is_inside outer holes p =
  let edge, is_left, m = destination outer p 0 in
  let way = Globe.(cross (if dot p m >= 0. then minus p m else plus p m) m) in
  let is_beside corner = Globe.dot way corner >= 0. in
  let crossed = ref 0 in
  (* so many edges from a corner on, with the side of the way on which they begin and end *)
  let count ring first edges begins ends =
    let i = ref first and side = ref begins in
    for left = edges - 1 downto 0 do
      let j = if !i + 1 = Array.length ring then 0 else !i + 1 in
      let next = if left = 0 then ends else is_beside ring.(j) in
      if next <> !side then begin
        let across = Globe.across ring.(!i) ring.(j) in
        let before = Globe.dot across p >= 0. in
        if before <> (Globe.dot across m >= 0.) && before <> !side then incr crossed
      end;
      i := j;
      side := next
    done
  in
  let n = Array.length outer in
  count outer (if edge + 1 = n then 0 else edge + 1) (n - 1) is_left (not is_left);
  List.iter (fun hole -> let side = is_beside hole.(0) in count hole 0 (Array.length hole) side side) holes;
  is_left <> (!crossed land 1 = 1)

let holds = function
  | [] -> fun _ -> false
  | outer :: holes ->
    let middle, least = cap outer in
    (* all that is outside of a cap around the ring is on one side of it *)
    let far = lazy (not (is_left_smaller outer)) in
    fun p -> if least > 0.01 && Globe.dot middle p < least -. 0.001 then Lazy.force far else is_inside outer holes p

(* ---- distances ------------------------------------------------------------------------------------------ *)

let to_ring p ring = let least = ref Float.infinity in Array.iteri (fun i a -> least := Float.min !least (Globe.to_arc p a (next ring i))) ring; !least

let distance p = function
  | Point q -> Globe.angle p q
  | Line l -> let least = ref Float.infinity in for i = 0 to Array.length l - 2 do least := Float.min !least (Globe.to_arc p l.(i) l.(i + 1)) done; !least
  | Polygon rings -> if holds rings p then 0. else List.fold_left (fun d ring -> Float.min d (to_ring p ring)) Float.infinity rings
