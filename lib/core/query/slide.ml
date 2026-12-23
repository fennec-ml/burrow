open Refused

type t = { add : Bson.t -> unit; remove : Bson.t -> unit; result : unit -> Bson.t }

let of_fold make () =
  let f : Fold.t = make () in
  { add = f.add; remove = ignore; result = f.result }

(* ---- numbers -------------------------------------------------------------------------------- *)

(* A sum that was a double once, or is no long, is whole again as soon as all its numbers are, but no more exact than that double.
   It is an int if it fits. *)
let total result () =
  let t = Total.make () and widest = ref 0 in
  let add (v : Bson.t) =
    widest := Int.max !widest (match v with Decimal128 _ -> 2 | Float _ -> 1 | _ -> 0);
    Total.add t v
  in
  let sum () =
    if not (Total.is_whole t) then Total.sum t
    else
      let sum = if !widest = 1 then Bson.Float (Total.double t) else Total.sum t in
      Option.fold ~none:sum ~some:Num.of_int64 (Num.to_long sum)
  in
  { add; remove = Total.remove t; result = (fun () -> result t (sum ())) }

let sum = total (fun _ sum -> sum)
let average = total (fun t sum -> match Total.count t with 0 -> Null | n -> Num.over sum (Int n))

let count () =
  let n = ref 0 in
  { add = (fun _ -> incr n); remove = (fun _ -> decr n); result = (fun () -> Int !n) }

let deviation ~sample () =
  let sum = Total.floats () and squares = Total.floats () and n = ref 0. and wild = ref 0 in
  let change by v =
    match Bson.as_float v with
    | Some x when Float.is_finite x ->
      if !n +. by = 0. then (n := 0.; List.iter Total.clear_floats [ sum; squares ])
      else begin
        let off = (!n *. x) -. Total.float sum in
        if !n > 0. then Total.add_float squares (off *. off *. by /. (!n *. (!n +. by)));
        Total.add_float sum (x *. by);
        n := !n +. by
      end
    | Some _ -> wild := !wild + int_of_float by
    | None -> ()
  in
  let result () : Bson.t =
    let by = if sample then !n -. 1. else !n in
    if !wild > 0 || by <= 0. then Null
    else if !n = 1. || Total.float squares < 0. then begin
      (* what is left there came from rounding *)
      Total.clear_floats squares;
      Int 0
    end
    else Float (sqrt (Total.float squares /. by))
  in
  { add = change 1.; remove = change (-1.); result }

(* An infinity or NaN is no part of the means, and counts only for as long as it is there: {!Total} takes it away again. *)
let covariance ~sample () =
  let xs = Total.make () and ys = Total.make () and products = Total.make () and n = ref 0 in
  let share t by = Num.over (Total.sum t) (Float (float_of_int by)) in
  let mean t : Bson.t = if !n = 0 then Int 0 else share t !n in
  let is_finite v = match Bson.as_float v with Some f -> Float.is_finite f | None -> false in
  let plain v = match Bson.as_float v with Some f when Float.is_nan f -> Bson.Float f | _ -> v in
  let pair change wild = function
    | Bson.Array [ x; y ] when Num.is_number x && Num.is_number y ->
      if is_finite x && is_finite y then change x y else wild products (Num.plus (plain x) (plain y))
    | _ -> ()
  in
  let add x y =
    let off = Num.minus x (mean xs) in
    incr n;
    Total.add xs x;
    Total.add ys y;
    Total.add products (Num.times off (Num.minus y (mean ys)))
  in
  let remove x y =
    let off = Num.minus y (mean ys) in
    decr n;
    Total.remove xs x;
    Total.remove ys y;
    Total.remove products (Num.times (Num.minus x (mean xs)) off);
    if !n = 0 then List.iter Total.clear [ xs; ys; products ]
  in
  let result () : Bson.t =
    let by = if sample then !n - 1 else !n in
    if by <= 0 then Null else if !n = 1 then Float 0. else share products by
  in
  { add = pair add Total.add; remove = pair remove Total.remove; result }

(* ---- the ends of an order ------------------------------------------------------------------------ *)

(* [each] gives what counts of a value *)
let sorted ~each compare result () =
  let all = Sorted.make compare in
  { add = each (Sorted.add all); remove = each (Sorted.remove all); result = (fun () -> result all) }

let known f v = if not (Fold.nothing v) then f v
let some n all at : Bson.t = Array (List.init (Int.min n (Sorted.size all)) at)
let min_n n = sorted ~each:known Bson.compare (fun all -> some n all (Sorted.get all))
let max_n n = sorted ~each:known Bson.compare (fun all -> some n all (fun i -> Sorted.(get all (size all - 1 - i))))
let alone slide () = let t = slide () in { t with result = (fun () -> match t.result () with Array (v :: _) -> v | _ -> Null) }
let min = alone (min_n 1)
let max = alone (max_n 1)

let in_turn _ _ = 0
let itself f v = f v
let first ?(compare = in_turn) n f = sorted ~each:itself compare (fun all -> some n all (fun i -> f (Sorted.get all i)))

let last ?(compare = in_turn) n f =
  sorted ~each:itself compare (fun all ->
      let size = Sorted.size all in
      some n all (fun i -> f (Sorted.get all (size - Int.min n size + i))))

let percentiles ps make =
  let each f v = match Bson.as_float v with Some x when not (Float.is_nan x) -> f x | _ -> () in
  sorted ~each Float.compare (fun all -> Fold.at_percentiles ps make (Sorted.size all) (Sorted.get all))

(* ---- all of them ------------------------------------------------------------------------------------- *)

let present f v = if v != Fold.missing then f v
let items all = List.init (Sorted.size all) (Sorted.get all)
let push = sorted ~each:present in_turn (fun all -> Array (items all))

let distinct all : Bson.t =
  let rec go = function a :: b :: rest when Bson.equal a b -> go (a :: rest) | a :: rest -> a :: go rest | [] -> [] in
  Array (go (items all))

let add_to_set = sorted ~each:present Bson.compare distinct
let union = sorted ~each:(Fold.elements "$setUnion") Bson.compare distinct
let concat = sorted ~each:(Fold.elements "$concatArrays") in_turn (fun all -> Array (items all))

(* ---- curves ------------------------------------------------------------------------------------------------ *)

let point : Bson.t -> Bson.t * Bson.t = function Array [ x; y ] -> (x, y) | _ -> (Null, Null)

(* the x of both kinds as numbers, and a difference of dates in milliseconds *)
let x_of op ~unit ~(codes : int * int * int) (x : Bson.t) : Bson.t =
  let with_unit, date, neither = codes in
  match (x, unit) with
  | Date ms, Some _ -> Int64 ms
  | _, Some _ -> refuse with_unit "%s with 'unit' expects the sortBy field to be a date" op
  | Date _, None -> refuse date "%s where the sortBy is a date requires a 'unit'" op
  | v, None -> if Num.is_number v then v else refuse neither "%s expects the sortBy field to be numeric" op

let derivative ~unit () =
  let points = Sorted.make in_turn in
  let change (y1 : Bson.t) (y2 : Bson.t) =
    match (y1, y2) with
    | _ when Fold.nothing y1 || Fold.nothing y2 -> refuse 5624903 "$derivative input must not be null or missing"
    | Date y1, Date y2 -> Num.minus (Int64 y2) (Int64 y1)
    | _ when Num.is_number y1 && Num.is_number y2 -> Num.minus y2 y1
    | _ -> refuse 14 "$derivative takes numbers or dates, not %s and %s" (Schema.type_name y1) (Schema.type_name y2)
  in
  let result () : Bson.t =
    let size = Sorted.size points in
    if size = 0 then Null
    else begin
      let x1, y1 = Sorted.get points 0 and x2, y2 = Sorted.get points (size - 1) in
      let x = x_of "$derivative" ~unit ~codes:(5624900, 5624901, 5624902) in
      let dx = Num.minus (x x2) (x x1) and dy = change y1 y2 in
      if Bson.compare dx (Int 0) = 0 then Null else match unit with None -> Num.over dy dx | Some unit -> Num.(times (over dy dx) unit)
    end
  in
  { add = (fun v -> Sorted.add points (point v)); remove = (fun v -> Sorted.remove points (point v)); result }

let integral ~unit () =
  let points = Sorted.make in_turn and sum = Total.make () in
  let area (x1, y1) (x2, y2) = Num.(over (times (minus x2 x1) (plus y1 y2)) (Float 2.)) in
  let read v =
    let x, y = point v in
    let is_place = match x with Date _ -> true | _ -> Num.is_number x in
    if not (is_place && Num.is_number y) then refuse 5423900 "$integral takes numbers, in the order of numbers or dates";
    (x_of "$integral" ~unit ~codes:(5423901, 5423902, 5423902) x, y)
  in
  let add v =
    let p = read v in
    if Sorted.size points > 0 then Total.add sum (area (Sorted.get points (Sorted.size points - 1)) p);
    Sorted.add points p
  and remove v =
    let p = read v in
    if Sorted.size points > 1 then Total.remove sum (area p (Sorted.get points 1));
    Sorted.remove points p
  in
  let result () : Bson.t =
    let area = match Sorted.size points with 0 -> Fold.missing | 1 -> Int 0 | _ -> Total.sum sum in
    match unit with _ when area == Fold.missing -> Null | None -> area | Some unit -> Num.over area unit
  in
  { add; remove; result }
