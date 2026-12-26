type t = { face : int; level : int; x : int; y : int }

let deepest = 28
let above t level = { t with level; x = t.x lsr (t.level - level); y = t.y lsr (t.level - level) }

let holds whole t =
  let deeper = t.level - whole.level in
  t.face = whole.face && deeper >= 0 && t.x lsr deeper = whole.x && t.y lsr deeper = whole.y

let parts t =
  let part x y = { t with level = t.level + 1; x = (2 * t.x) + x; y = (2 * t.y) + y } in
  [ part 0 0; part 0 1; part 1 0; part 1 1 ]

(* ---- where they are ---------------------------------------------------------------------------- *)

type frame = { on_plane : bool; from : float; width : float }

let sphere = { on_plane = false; from = -1.; width = 2. }
let plane ~from ~until = { on_plane = true; from; width = until -. from }
let whole face = { face; level = 0; x = 0; y = 0 }
let faces frame = if frame.on_plane then [ whole Cube.faces ] else List.init Cube.faces whole

(* The bits of x and y come by turns, and that of x first. So it is x that decides, unless the first bit in which the two differ is a higher one in y. *)
let compare a b =
  let start t n = n lsl (deepest - t.level) in
  let x = start a a.x and x' = start b b.x and y = start a a.y and y' = start b b.y in
  let across = x lxor x' and up = y lxor y' in
  if a.face <> b.face then Int.compare a.face b.face else if across < up && across < across lxor up then Int.compare y y' else Int.compare x x'

let in_a_row = 1 lsl deepest

let at { from; width; _ } face u v =
  let number u = Int.max 0 (Int.min (in_a_row - 1) (int_of_float ((u -. from) /. width *. float_of_int in_a_row))) in
  { face; level = deepest; x = number u; y = number v }

let of_point p =
  let face = Cube.face p in
  let q = Cube.toward face p in
  at sphere face (q.x /. q.z) (q.y /. q.z)

let on_plane frame x y = at frame Cube.faces x y

let over frame face ~left ~low ~right ~high =
  let rec go a b =
    if b.x - a.x > 1 || b.y - a.y > 1 then go (above a (a.level - 1)) (above b (b.level - 1))
    else List.sort_uniq compare [ a; { a with y = b.y }; { b with y = a.y }; b ]
  in
  go (at frame face left low) (at frame face right high)

let[@inline] half frame t = 0.5 *. frame.width /. float_of_int (1 lsl t.level)
let[@inline] along frame half n = Unfused.add frame.from (float_of_int ((2 * n) + 1)) half
let middle frame t = let half = half frame t in (along frame half t.x, along frame half t.y)

(* ---- keys -----------------------------------------------------------------------------------------

   The first byte is one that no encoded value begins with, and says whether it is a point, and on which face. Then come the bits
   of x and y by turns. What is not a point has a one behind the bits of its level, and in the last bit whether it is inside.
   They are put together from two halves, for in JavaScript a number has 32 bits. *)

let size = 8
let points = 0x20 and areas = 0x28
let bits = 14

(* so many bits, with a zero before each *)
let spread n =
  let n = (n lor (n lsl 8)) land 0x00ff00ff in
  let n = (n lor (n lsl 4)) land 0x0f0f0f0f in
  let n = (n lor (n lsl 2)) land 0x33333333 in
  (n lor (n lsl 1)) land 0x55555555

(* the bits of x and y by turns, and one more that is added to them *)
let key kind t ?bit ?(last = 0) () =
  let below = deepest - t.level in
  let x = t.x lsl below and y = t.y lsl below and lowest = (1 lsl bits) - 1 and half = 2 * bits in
  let high = (spread (x lsr bits) lsl 1) lor spread (y lsr bits) and low = (spread (x land lowest) lsl 1) lor spread (y land lowest) lor last in
  let high, low = match bit with None -> (high, low) | Some n when n < half -> (high, low + (1 lsl n)) | Some n -> (high + (1 lsl (n - half)), low) in
  let high = high + (low lsr half) in
  let b = Bytes.create size in
  Bytes.set_uint8 b 0 (kind + t.face + (high lsr half));
  Bytes.set_uint16_be b 1 ((high lsr 12) land 0xffff);
  Bytes.set_uint16_be b 3 (((high land 0xfff) lsl 4) lor ((low lsr 24) land 0xf));
  Bytes.set_uint8 b 5 ((low lsr 16) land 0xff);
  Bytes.set_uint16_be b 6 (low land 0xffff);
  Bytes.unsafe_to_string b

let point t = key points t ()
let first = point
let behind t = key points t ~bit:(2 * (deepest - t.level)) ()
let area t ~inside = key areas t ~bit:((2 * (deepest - t.level)) - 1) ~last:(Bool.to_int inside) ()
let is_area key = key <> "" && Char.code key.[0] >= areas
let first_area t = key areas t ()
let behind_area t = key areas t ~bit:(2 * (deepest - t.level)) ()

let%fixture any width = Random.float (2. *. width) -. width

(* as many near the poles and the date line, and in one town, as anywhere *)
let%fixture place () =
  match Random.int 5 with
  | 0 -> (any 180., Float.copy_sign (90. -. (10. ** any 3.)) (any 1.) |> Float.max (-90.) |> Float.min 90.)
  | 1 -> (Float.copy_sign (180. -. Random.float 0.1) (any 1.), any 90.)
  | 2 -> (13.4 +. any 0.1, 52.5 +. any 0.1)
  | _ -> (any 180., any 90.)

let%fixture point_of_places (x, y) = Globe.point x y

let%test_unit "keys of cells" =
  Random.init 4;
  for _ = 1 to 5000 do
    let deep = of_point (point_of_places (place ())) in
    let level = Random.int deepest in
    let cell = above deep level in
    let other = of_point (point_of_places (place ())) in
    let within (c : t) = c.face = cell.face && above c level = cell in
    let between key first behind = first <= key && key < behind in
    Hunt_unit.check "it is in the one above" (between (point deep) (first cell) (behind cell));
    Hunt_unit.check "and another if it is" (between (point other) (first cell) (behind cell) = within other);
    let part = above deep (level + Random.int (deepest - level)) and other = above other (Random.int deepest) in
    let inside = Random.bool () in
    Hunt_unit.check "areas too" (between (area part ~inside) (first_area cell) (behind_area cell));
    Hunt_unit.check "and no others" (between (area other ~inside) (first_area cell) (behind_area cell) = (other.level >= level && within other));
    let is_as_its_key a b = Int.compare (compare a b) 0 = Int.compare (String.compare (first a) (first b)) 0 in
    Hunt_unit.check "in the order of their keys" (is_as_its_key cell other && is_as_its_key other cell && is_as_its_key part cell && is_as_its_key part (above deep level));
    Hunt_unit.check "inside is next to it" (area part ~inside:false < area part ~inside:true);
    Hunt_unit.check "so long" (String.length (area part ~inside) = size)
  done
