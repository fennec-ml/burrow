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
    Total.enter t v
  in
  let sum () =
    if not (Total.is_whole t) then Total.sum t
    else
      let sum = if !widest = 1 then Bson.Float (Total.double t) else Total.sum t in
      Option.fold ~none:sum ~some:Num.of_int64 (Num.to_long sum)
  in
  { add; remove = Total.leave t; result = (fun () -> result t (sum ())) }

let sum = total (fun _ sum -> sum)
let average = total (fun t sum -> match Total.count t with 0 -> Null | n -> Num.over sum (Int n))

let count () =
  let n = ref 0 in
  { add = (fun _ -> incr n); remove = (fun _ -> decr n); result = (fun () -> Int !n) }

(* An infinity or NaN makes it null. When no other number is left all begins anew: a mongod forgets then what is still in the window. *)
let deviation ~sample () =
  let sum = Total.floats () and squares = Total.floats () and n = ref 0. and wild = ref 0 in
  let change by v =
    match Bson.as_float v with
    | Some x when Float.is_finite x ->
      if !n +. by = 0. then (n := 0.; wild := 0; List.iter Total.clear [ sum; squares ])
      else begin
        let off = Unfused.add (-.Total.float sum) !n x in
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
      Total.clear squares;
      Int 0
    end
    else Float (sqrt (Total.float squares /. by))
  in
  { add = change 1.; remove = change (-1.); result }

type pairs = { mutable n : int; xs : Total.t; ys : Total.t; products : Total.t; wild : Total.t }

let no_pairs () = { n = 0; xs = Total.make (); ys = Total.make (); products = Total.make (); wild = Total.make () }

(* Pairs with an infinity or NaN have a sum of their own, which counts while it is not finite. This too begins anew when no other pair
   is left. *)
let covariance ~sample () =
  let pairs = ref (no_pairs ()) in
  let mean p t : Bson.t = if p.n = 0 then Int 0 else Num.over (Total.sum t) (Int p.n) in
  (* by a double: among decimals that has other digits than a whole number *)
  let share t by = Num.over (Total.sum t) (Float (float_of_int by)) in
  let is_finite v = Float.is_finite (Num.to_float v) in
  let plain v : Bson.t = if Float.is_nan (Num.to_float v) then Float Float.nan else v in
  let pair change change_wild = function
    | Bson.Array [ x; y ] when Num.is_number x && Num.is_number y ->
      if is_finite x && is_finite y then change !pairs x y else change_wild !pairs.wild (Num.plus (plain x) (plain y))
    | _ -> ()
  in
  let add p x y =
    let off = Num.minus x (mean p p.xs) in
    p.n <- p.n + 1;
    Total.enter p.xs x;
    Total.enter p.ys y;
    if p.n > 1 then Total.enter p.products (Num.times off (Num.minus y (mean p p.ys)))
  in
  let remove p x y =
    let off = Num.minus y (mean p p.ys) in
    p.n <- p.n - 1;
    Total.leave p.xs x;
    Total.leave p.ys y;
    if p.n = 0 then pairs := no_pairs () else Total.leave p.products (Num.times (Num.minus x (mean p p.xs)) off)
  in
  let result () : Bson.t =
    let p = !pairs in
    let by = if sample then p.n - 1 else p.n and wild = Total.sum p.wild in
    if by <= 0 then Null
    else if p.n = 1 then Float 0.
    else if is_finite wild then share p.products by
    else Num.plus (share p.products by) wild
  in
  { add = pair add Total.enter; remove = pair remove Total.leave; result }

(* ---- the ends of an order ------------------------------------------------------------------------ *)

(* [each] gives what counts of a value *)
let sorted ~each compare result () =
  let all = Sorted.make compare in
  { add = each (Sorted.add all); remove = each (Sorted.remove all); result = (fun () -> result all) }

(* Each value goes with what the collation sees of it, as in Fold. *)
let by_seen (a, _) (b, _) = Bson.compare a b
let seen collation each f = each (fun v -> f (Collation.value collation v, v))

let known f v = if not (Fold.nothing v) then f v
let some n all at : Bson.t = Array (List.init (Int.min n (Sorted.size all)) at)
let min_n ?collation n = sorted ~each:(seen collation known) by_seen (fun all -> some n all (fun i -> snd (Sorted.get all i)))
let max_n ?collation n = sorted ~each:(seen collation known) by_seen (fun all -> some n all (fun i -> snd Sorted.(get all (size all - 1 - i))))

(* Two stacks: the older ones wait as the best of each and of all that came after it, the newer ones as they came. When no older one
   is left, the newer ones are turned around. *)
let best is_better ?collation () =
  let none = (Bson.Null, Bson.Null) in
  let better older newer = if older == none then newer else if newer == none || is_better (by_seen older newer) then older else newer in
  let older = ref [] and newer = ref [] and best_of_newer = ref none in
  let add v =
    newer := v :: !newer;
    best_of_newer := better !best_of_newer v
  in
  let rec turn best = function
    | [] -> ()
    | v :: rest ->
      let best = better v best in
      older := best :: !older;
      turn best rest
  in
  let remove _ =
    if List.is_empty !older then begin
      turn none !newer;
      newer := [];
      best_of_newer := none
    end;
    older := List.tl !older
  in
  let result () = snd (better (match !older with [] -> none | best :: _ -> best) !best_of_newer) in
  { add = seen collation known add; remove = known remove; result }

let min = best (fun c -> c <= 0)
let max = best (fun c -> c > 0)

let in_turn _ _ = 0
let itself f v = f v
let first ?(compare = in_turn) n f = sorted ~each:itself compare (fun all -> some n all (fun i -> f (Sorted.get all i)))

let last ?(compare = in_turn) n f =
  sorted ~each:itself compare (fun all ->
      let size = Sorted.size all in
      some n all (fun i -> f (Sorted.get all (size - Int.min n size + i))))

let percentiles ps make =
  let each f v = match Bson.as_float v with Some x when not (Float.is_nan x) -> f x | _ -> () in
  sorted ~each Fold.compare_numbers (fun all -> Fold.at_percentiles ps make (Sorted.size all) (Sorted.get all))

(* ---- all of them ------------------------------------------------------------------------------------- *)

let present f v = if v != Fold.missing then f v
let items all = List.init (Sorted.size all) (Sorted.get all)
let push = sorted ~each:present in_turn (fun all -> Array (items all))

let[@tail_mod_cons] rec once = function a :: b :: rest when by_seen a b = 0 -> once (a :: rest) | (_, v) :: rest -> v :: once rest | [] -> []
let distinct ~each collation = sorted ~each:(seen collation each) by_seen (fun all -> Array (once (items all)))

let add_to_set ?collation = distinct ~each:present collation
let union ?collation = distinct ~each:(Fold.elements "$setUnion") collation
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
    if Sorted.size points > 0 then Total.enter sum (area (Sorted.get points (Sorted.size points - 1)) p);
    Sorted.add points p
  and remove v =
    let p = read v in
    if Sorted.size points > 1 then Total.leave sum (area p (Sorted.get points 1));
    Sorted.remove points p
  in
  let result () : Bson.t =
    let area = match Sorted.size points with 0 -> Fold.missing | 1 -> Int 0 | _ -> Total.sum sum in
    match unit with _ when area == Fold.missing -> Null | None -> area | Some unit -> Num.over area unit
  in
  { add; remove; result }
