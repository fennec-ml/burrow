type t = Point of Globe.t | Line of Globe.t array | Polygon of Ring.t list | Drawn of { border : Ring.t; is_inside : bool }

let polygon rings = Polygon (List.map Ring.make rings)
let drawn points = let border = Ring.make points in Drawn { border; is_inside = border.points == points }

let circle = function
  | Point p -> Globe.around [| p |]
  | Line l -> Globe.around l
  | Polygon ({ circle; _ } :: _) -> circle
  | Polygon [] | Drawn _ -> Globe.everywhere

let holds t p =
  match t with
  | Point _ | Line _ -> false
  | Polygon rings -> List.fold_left (fun is_in ring -> is_in <> Ring.holds ring p) false rings
  | Drawn { border; is_inside } -> Ring.holds border p = is_inside

(* ---- distances ------------------------------------------------------------------------------------------ *)

let to_arc p a b = Globe.angle p (Globe.nearest p a b)

let to_ring p { Ring.points; _ } =
  let least = ref Float.infinity in
  Array.iteri (fun i a -> least := Float.min !least (to_arc p a (Ring.next points i))) points;
  !least

let distance p t =
  match t with
  | Point q -> Globe.angle p q
  | Line l -> let least = ref Float.infinity in for i = 0 to Array.length l - 2 do least := Float.min !least (to_arc p l.(i) l.(i + 1)) done; !least
  | _ when holds t p -> 0.
  | Polygon rings -> List.fold_left (fun d ring -> Float.min d (to_ring p ring)) Float.infinity rings
  | Drawn { border; _ } -> to_ring p border
