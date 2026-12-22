let missing = Bson.Symbol "missing"

module Table = Hashtbl.Make (Bson)

type t = { add : Bson.t -> unit; result : unit -> Bson.t }

let nothing v = v == missing || v = Bson.Null

let sum () =
  let total = ref (Bson.Int 0) in
  let add v =
    if Num.is_number v then
      total :=
        match Num.add !total v with
        | Some t -> t
        | None -> Float (Option.get (Bson.as_float !total) +. Option.get (Bson.as_float v))
  in
  { add; result = (fun () -> !total) }

let average () =
  let total = sum () and n = ref 0 in
  { add = (fun v -> if Num.is_number v then (incr n; total.add v));
    result =
      (fun () ->
        if !n = 0 then Null
        else
          match total.result () with
          | Decimal128 _ as d -> Decimal128 (Decimal.to_string (Decimal.div (Bson.decimal d) (Decimal.of_int64 (Int64.of_int !n))))
          | t -> Float (Option.get (Bson.as_float t) /. float_of_int !n)) }

let best better () =
  let best = ref Bson.Null in
  { add = (fun v -> if (not (nothing v)) && (!best = Null || better (Bson.compare v !best)) then best := v);
    result = (fun () -> !best) }

let min = best (fun c -> c < 0)
let max = best (fun c -> c > 0)

let deviation ~sample () =
  let n = ref 0. and mean = ref 0. and squares = ref 0. in
  let add v =
    match Bson.as_float v with
    | None -> ()
    | Some x ->
      n := !n +. 1.;
      let d = x -. !mean in
      mean := !mean +. (d /. !n);
      squares := !squares +. (d *. (x -. !mean))
  in
  let result () : Bson.t =
    let by = if sample then !n -. 1. else !n in
    if by <= 0. then Null else Float (sqrt (!squares /. by))
  in
  { add; result }

let or_null v = if v == missing then Bson.Null else v

let first () =
  let found = ref None in
  { add = (fun v -> if !found = None then found := Some (or_null v)); result = (fun () -> Option.value ~default:Bson.Null !found) }

let last () =
  let found = ref Bson.Null in
  { add = (fun v -> found := or_null v); result = (fun () -> !found) }

let count () =
  let n = ref 0L in
  { add = (fun _ -> n := Int64.succ !n); result = (fun () -> Num.of_int64 !n) }

let push () =
  let l = ref [] in
  { add = (fun v -> if v != missing then l := v :: !l); result = (fun () -> Array (List.rev !l)) }

let add_to_set () =
  let seen = Table.create 16 and l = push () in
  { l with add = (fun v -> if v != missing && not (Table.mem seen v) then (Table.add seen v (); l.add v)) }

let merge () =
  let merged = ref [] in
  let set (k, v) =
    if List.mem_assoc k !merged then merged := List.map (fun (l, w) -> (l, if l = k then v else w)) !merged
    else merged := !merged @ [ (k, v) ]
  in
  let add (v : Bson.t) =
    match v with
    | Document d -> if !merged = [] then merged := d else List.iter set d
    | v when nothing v -> ()
    | v -> Refused.refuse 40400 "$mergeObjects requires object inputs, but input %s is of type %s" (Bson.to_string v) (Schema.type_name v)
  in
  { add; result = (fun () -> Document !merged) }

let first_n n () =
  let l = ref [] and size = ref 0 in
  { add = (fun v -> if !size < n then (incr size; l := or_null v :: !l)); result = (fun () -> Array (List.rev !l)) }

let last_n n () =
  let q = Queue.create () in
  { add =
      (fun v ->
        Queue.add (or_null v) q;
        if Queue.length q > n then ignore (Queue.pop q));
    result = (fun () -> Array (List.of_seq (Queue.to_seq q))) }

let extreme_n order n () =
  let l = ref [] and size = ref 0 in
  let rec insert v = function x :: rest when order x v <= 0 -> x :: insert v rest | rest -> v :: rest in
  let add v =
    if not (nothing v) then begin
      l := insert v !l;
      incr size;
      if !size > n then (l := List.filteri (fun i _ -> i < n) !l; size := n)
    end
  in
  { add; result = (fun () -> Array !l) }

let min_n = extreme_n Bson.compare
let max_n = extreme_n (fun a b -> Bson.compare b a)

let percentiles ps make () =
  let l = ref [] in
  let result () =
    let a = Array.of_list !l in
    Array.sort Float.compare a;
    let n = Array.length a in
    let at p = if n = 0 then Bson.Null else Bson.Float a.(Stdlib.max 0 (Stdlib.min (n - 1) (int_of_float (ceil (p *. float_of_int n)) - 1))) in
    make (List.map at ps)
  in
  { add = (fun v -> match Bson.as_float v with Some f when not (Float.is_nan f) -> l := f :: !l | _ -> ()); result }
