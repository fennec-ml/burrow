type t = Point of Sphere.t | Line of Sphere.t array | Polygon of Sphere.t array list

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
    let y = Sphere.(dot o (cross (minus a o) (minus b o))) and x = 1. +. Sphere.dot o a +. Sphere.dot a b +. Sphere.dot b o in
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

(* ---- the corner that every way out is counted from ------------------------------------------------- *)

let middle ring i = Sphere.(unit (plus ring.(i) (next ring i)))

(* An arc from [p] to the middle of the first edge arrives on the inside or on the outside of that, and every other edge that
   it crosses on its way changes which of the two it is on. *)
let holds rings p =
  match rings with
  | [] -> false
  | outer :: _ ->
    let m = middle outer 0 in
    let way = Sphere.cross p m in
    let crossed = ref 0 in
    let count ring =
      let side = ref (Sphere.dot way ring.(0) >= 0.) in
      for i = 0 to Array.length ring - 1 do
        let b = next ring i in
        let side' = Sphere.dot way b >= 0. in
        if side' <> !side && not (ring == outer && i = 0) then begin
          let n = Sphere.across ring.(i) b in
          let before = Sphere.dot n p >= 0. in
          if before <> (Sphere.dot n m >= 0.) && before <> !side then incr crossed
        end;
        side := side'
      done
    in
    List.iter count rings;
    Sphere.(dot (across outer.(0) outer.(1)) p) > 0. <> (!crossed land 1 = 1)

(* ---- distances ------------------------------------------------------------------------------------------ *)

let to_ring p ring = let least = ref Float.infinity in Array.iteri (fun i a -> least := Float.min !least (Sphere.to_arc p a (next ring i))) ring; !least

let distance p = function
  | Point q -> Sphere.angle p q
  | Line l -> let least = ref Float.infinity in for i = 0 to Array.length l - 2 do least := Float.min !least (Sphere.to_arc p l.(i) l.(i + 1)) done; !least
  | Polygon rings -> if holds rings p then 0. else List.fold_left (fun d ring -> Float.min d (to_ring p ring)) Float.infinity rings
