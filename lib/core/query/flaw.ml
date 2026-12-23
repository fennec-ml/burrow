exception Found of string

let found format = Printf.ksprintf (fun why -> raise (Found why)) format

(* what two rings have in common, as far as it is known *)
type common = { touches : int; corner : Globe.t option }

let in_ring i { Ring.points; _ } k l =
  let k = Int.min k l and l = Int.max k l in
  (* edges that follow each other have a corner in common *)
  if l - k > 1 && l - k < Array.length points - 1 then
    match Side.crossing points.(k) (Ring.next points k) points.(l) (Ring.next points l) with
    | 1 -> found "Edges %d and %d cross" k l
    | 0 -> found "Loop %d has a vertex twice" i
    | _ -> ()

let check rings figure =
  let all = Array.of_list rings in
  let common = Array.make_matrix (Array.length all) (Array.length all) { touches = 0; corner = None } in
  let between i a k j b l =
    let p = a.Ring.points.(k) and p' = Ring.next a.points k and q = b.Ring.points.(l) and q' = Ring.next b.points l in
    let corner = List.find_opt (fun p -> Globe.(same p q || same p q')) [ p; p' ] and before = common.(i).(j) in
    if Globe.((same p q && same p' q') || (same p q' && same p' q)) then found "Loop %d has an edge of loop %d" j i;
    (match (before.corner, corner) with
    | Some c, Some c' when i = 0 && not (Globe.same c c') -> found "Loop %d shares more than one vertex with loop %d" j i
    | _ -> ());
    common.(i).(j) <- { touches = before.touches lor Ring.touch a k b l; corner = (if corner = None then before.corner else corner) }
  in
  Area.own_pairs figure (fun k l ->
      let i, a, k = Ring.of_edge rings k and j, b, l = Ring.of_edge rings l in
      if i = j then in_ring i a k l else if i < j then between i a k j b l else between j b l i a k);
  for j = 1 to Array.length all - 1 do
    if Ring.place common.(0).(j).touches all.(0) all.(j) <> Inside then found "Secondary loops not contained by first exterior loop - secondary loops must be holes";
    for i = 1 to j - 1 do
      let touches = common.(i).(j).touches in
      if Ring.(place touches all.(i) all.(j) <> Outside || place (turned touches) all.(j) all.(i) <> Outside) then found "Loop %d crosses loop %d" i j
    done
  done

let find (figure : Area.figure) =
  let rings = match figure.shape with Polygon rings -> rings | Drawn { border; _ } -> [ border ] | Point _ | Line _ -> [] in
  match if rings <> [] then check rings figure with () -> None | exception Found why -> Some why
