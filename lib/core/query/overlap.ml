open Area

(* where along an edge, between 0 and 1, the border of the piece touches or crosses it *)
let cuts p e =
  let du = e.u2 -. e.u1 and dv = e.v2 -. e.v1 in
  let square = (du *. du) +. (dv *. dv) and near = near *. (Float.abs du +. Float.abs dv) in
  let along u v = ((du *. (u -. e.u1)) +. (dv *. (v -. e.v1))) /. square and above u v = (du *. (v -. e.v1)) -. (dv *. (u -. e.u1)) in
  let found = ref [] in
  let add u v = let t = along u v in if t > 0. && t < 1. then found := t :: !found in
  beside p e (fun o ->
      let a = above o.u1 o.v1 and b = above o.u2 o.v2 in
      if Float.abs a <= near then add o.u1 o.v1;
      if Float.abs b <= near then add o.u2 o.v2;
      if Float.abs a > near && Float.abs b > near && a > 0. <> (b > 0.) then
        let t = a /. (a -. b) in
        add (o.u1 +. (t *. (o.u2 -. o.u1))) (o.v1 +. (t *. (o.v2 -. o.v1))));
  !found

(* Between those the edge is inside, outside or along the border as a whole, and the middle of such a part tells which. A part that is
   as short as what a border is wide tells nothing, but an edge that is so short is somewhere, too. *)
let see_parts p e see =
  let du = e.u2 -. e.u1 and dv = e.v2 -. e.v1 in
  let part from until =
    let t = 0.5 *. (from +. until) in
    let at () = where p (e.u1 +. (t *. du)) (e.v1 +. (t *. dv)) ~du ~dv in
    if (until -. from) *. (Float.abs du +. Float.abs dv) > 4. *. near then see (at ())
    else if until -. from = 1. then ( match at () with (Inside | Outside) as where -> see where | Along | Against -> ());
    until
  in
  ignore (List.fold_left part 0. (List.sort Float.compare (1. :: cuts p e)))

let touches p e =
  let is_on u v = where p u v ~du:0. ~dv:0. <> Outside in
  is_on e.u1 e.v1 || is_on e.u2 e.v2 || cuts p e <> []

exception Yes

(* each edge of [b], with the piece of [a] on the same face *)
let some_edge a b test =
  let on (p : piece) = let q = List.find_opt (fun (q : piece) -> q.face = p.face) a in each p (fun _ e -> if test q e then raise_notrace Yes) in
  match List.iter on b with () -> false | exception Yes -> true

let some_part a b test =
  let see where = if test where then raise_notrace Yes in
  some_edge a b (fun p e -> (match p with Some p -> see_parts p e see | None -> see Outside); false)

let is_in = function Inside | Along -> true | Outside | Against -> false
let within a b =
  let a = Lazy.force a.pieces in
  match b.shape with
  | Point p -> has (Round a) p
  | Line _ -> not (some_part a (Lazy.force b.pieces) (fun w -> not (is_in w)))
  | Polygon _ -> let b = Lazy.force b.pieces in not (some_part a b (fun w -> not (is_in w)) || some_part b a (( = ) Inside))

let rec meet a b =
  let pieces f = Lazy.force f.pieces in
  match (a.shape, b.shape) with
  | _, Point p -> has (Round (pieces a)) p
  | Point _, _ | Line _, Polygon _ -> meet b a
  | Line _, Line _ -> some_edge (pieces a) (pieces b) (fun p e -> match p with Some p -> touches p e | None -> false)
  | Polygon _, Line _ -> some_part (pieces a) (pieces b) is_in
  | Polygon _, Polygon _ -> some_part (pieces a) (pieces b) is_in || some_part (pieces b) (pieces a) (( = ) Inside)
