exception Found of string

let found format = Printf.ksprintf (fun why -> raise (Found why)) format

let is_crossing (a : Area.edge) (b : Area.edge) =
  (* on which side of [e] a point is: 0 if rounding may have put it there *)
  let side (e : Area.edge) u v =
    let du = e.u2 -. e.u1 and dv = e.v2 -. e.v1 and u = u -. e.u1 and v = v -. e.v1 in
    let above = (du *. v) -. (dv *. u) in
    if Float.abs above <= 1e-15 *. (Float.abs du +. Float.abs dv +. Float.abs u +. Float.abs v) then 0 else if above > 0. then 1 else -1
  in
  side a b.u1 b.v1 * side a b.u2 b.v2 < 0 && side b a.u1 a.v1 * side b a.u2 a.v2 < 0

let find rings pieces =
  let names = Array.concat (List.mapi (fun i ring -> Array.mapi (fun at _ -> (i, ring, at)) ring) rings) in
  let shared = ref [] in
  let touch p a b =
    let i, ring, m = names.(p.Area.names.(a)) and j, other, n = names.(p.names.(b)) in
    if not (i = j && (abs (m - n) <= 1 || abs (m - n) = Array.length ring - 1)) then
    let from = ring.(m) and until = Shape.next ring m and from' = other.(n) and until' = Shape.next other n in
    let corner = if Globe.(same from from' || same from until') then Some from else if Globe.(same until from' || same until until') then Some until else None in
    match corner with
    | None -> if is_crossing (Area.edge p a) (Area.edge p b) then if i = j then found "Edges %d and %d cross" (Int.min m n) (Int.max m n) else found "Loop %d crosses loop %d" i j
    | Some _ when i = j -> found "Loop %d has a vertex twice" i
    | Some c ->
      let i, j = (Int.min i j, Int.max i j) in
      if List.exists (fun (k, l, d) -> k = i && l = j && not (Globe.same c d)) !shared then found "Loop %d shares more than one vertex with loop %d" j i;
      shared := (i, j, c) :: !shared
  in
  let is_seen = Array.make (List.length rings) false in
  let hole p at _ =
    let i, _, _ = names.(p.Area.names.(at)) in
    if i > 0 && not is_seen.(i) then begin
      is_seen.(i) <- true;
      if Area.around_left p at <> 1 then found "Secondary loops not contained by first exterior loop - secondary loops must be holes"
    end
  in
  match
    List.iter (fun p -> Area.pairs p (fun a b -> if p.names.(a) >= 0 && p.names.(b) >= 0 then touch p a b)) pieces;
    List.iter (fun p -> Area.each p (hole p)) pieces
  with
  | () -> None
  | exception Found why -> Some why
