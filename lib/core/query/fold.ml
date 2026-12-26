open Refused

let missing = Bson.Symbol "missing"

module Table = Hashtbl.Make (Bson)

let table l =
  let t = Table.create 64 in
  List.iteri (fun i v -> Pace.at i; Table.replace t v ()) l;
  t

let among l = if Wide.few l then fun v -> List.exists (Bson.equal v) l else Table.mem (table l)

type t = { add : Bson.t -> unit; result : unit -> Bson.t }

let nothing (v : Bson.t) = match v with Null -> true | _ -> v == missing
let or_null v = if v == missing then Bson.Null else v
let seen collation v = if v == missing then v else Collation.value collation v

(* ---- numbers ------------------------------------------------------------------------ *)

let total result () =
  let t = Total.make () in
  { add = Total.add t; result = (fun () -> result t) }

let sum = total Total.sum
let average = total Total.average

type moments = { mutable count : float; mutable mean : float; mutable squares : float }

let deviation ~sample () =
  let m = { count = 0.; mean = 0.; squares = 0. } in
  let add v =
    match Bson.as_float v with
    | None -> ()
    | Some x ->
      m.count <- m.count +. 1.;
      let off = x -. m.mean in
      m.mean <- m.mean +. (off /. m.count);
      m.squares <- Unfused.add m.squares off (x -. m.mean)
  in
  let result () : Bson.t =
    let by = if sample then m.count -. 1. else m.count in
    if by <= 0. then Null else Float (Total.or_no_number (sqrt (m.squares /. by)))
  in
  { add; result }

let%fixture equal what expected got = Hunt_unit.check_eq what ~show:Fun.id ~expected ~got

let%test_unit "a deviation" =
  let deviation = deviation ~sample:false () in
  List.iter (fun x -> deviation.add (Bson.float x)) [ 1.8; 6.1; -2.4; -2.9; -3.8 ];
  equal "of five numbers" "3.708692491970721" (Ejson.to_relaxed_string (deviation.result ()))

let count () =
  let n = ref 0 in
  { add = (fun _ -> incr n); result = (fun () -> Num.of_int64 (Int64.of_int !n)) }

let is_share p = not (p < 0. || p > 1.)

let at_percentiles ps make size get =
  let at p = if size = 0 then Bson.Null else Bson.Float (get (Int.max 0 (Int.min (size - 1) (int_of_float (ceil (p *. float_of_int size)) - 1)))) in
  make (List.map at ps)

let compare_numbers a b = match Float.compare a b with 0 -> Bool.compare (Float.sign_bit b) (Float.sign_bit a) | c -> c

let percentiles ps make () =
  let all = Sorted.make compare_numbers in
  let add v = match Bson.as_float v with Some f when not (Float.is_nan f) -> Sorted.add all f | _ -> () in
  { add; result = (fun () -> at_percentiles ps make (Sorted.size all) (Sorted.get all)) }

(* ---- the smallest and the largest -------------------------------------------------------- *)

(* Each value goes with what the collation sees of it, which is what they are compared by. *)
let by_seen (a, _) (b, _) = Bson.compare a b

let best sign ?collation () =
  let best = ref Bson.Null and seen_of_best = ref Bson.Null in
  let add v =
    let seen = Collation.value collation v in
    if (match !best with Null -> true | _ -> sign * Bson.compare seen !seen_of_best < 0) then begin
      best := v;
      seen_of_best := seen
    end
  in
  { add = (fun v -> if not (nothing v) then add v); result = (fun () -> !best) }

let min = best 1
let max = best (-1)

let min_n ?collation n () =
  let best = Best.make n by_seen in
  { add = (fun v -> if not (nothing v) then Best.add best (Collation.value collation v, v)); result = (fun () -> Array (List.map snd (Best.list best))) }

(* Of equal values the last comes first here, and the first makes room for a larger one. *)
let max_n ?collation n () =
  let best = Sorted.make by_seen in
  let add v =
    if Sorted.size best < n then Sorted.add best v
    else
      let least = Sorted.get best 0 in
      if by_seen least v < 0 then begin
        Sorted.remove best least;
        Sorted.add best v
      end
  in
  let result () = let size = Sorted.size best in Bson.Array (List.init size (fun i -> snd (Sorted.get best (size - 1 - i)))) in
  { add = (fun v -> if not (nothing v) then add (Collation.value collation v, v)); result }

(* ---- by place ------------------------------------------------------------------------------- *)

let last () =
  let found = ref Bson.Null in
  { add = (fun v -> found := or_null v); result = (fun () -> !found) }

let first_n n () =
  let l = ref [] and left = ref n in
  { add = (fun v -> if !left > 0 then (decr left; l := or_null v :: !l)); result = (fun () -> Array (List.rev !l)) }

let last_n n () =
  let q = Queue.create () in
  { add =
      (fun v ->
        Queue.add (or_null v) q;
        if Queue.length q > n then ignore (Queue.pop q));
    result = (fun () -> Array (List.of_seq (Queue.to_seq q))) }

(* ---- all of them -------------------------------------------------------------------------------- *)

(* MongoDB has room for so many bytes in an array that a group gathers. *)
let most_bytes = 100 lsl 20
let too_large () = refuse 146 "an array that a group gathers would have more than 100 MB"
let rec digits n = if n < 10 then 1 else 1 + digits (n / 10)

let push () =
  let l = ref [] and count = ref 0 and size = ref 0 in
  let add v =
    if v != missing then begin
      size := !size + 2 + digits !count + Codec.length v;
      if !size > most_bytes then too_large ();
      incr count;
      l := v :: !l
    end
  in
  { add; result = (fun () -> Array (List.rev !l)) }

let add_to_set ?collation () =
  let known = Table.create 8 and l = push () in
  let add v =
    let seen = Collation.value collation v in
    if not (Table.mem known seen) then begin
      Table.add known seen ();
      l.add v
    end
  in
  { l with add = (fun v -> if v != missing then add v) }

let elements op f (v : Bson.t) =
  match v with
  | Array l -> List.iter f l
  | _ when v == missing -> ()
  | _ -> refuse 14 "%s takes arrays, not %s" op (Schema.type_name v)

let concat () = let all = push () in { all with add = elements "$concatArrays" all.add }
let union ?collation () = let all = add_to_set ?collation () in { all with add = elements "$setUnion" all.add }

(* in the place of the field of that name, or behind the others *)
let[@tail_mod_cons] rec put name v = function
  | [] -> [ (name, v) ]
  | (k, _) :: rest when Bson.same_name k name -> (name, v) :: rest
  | field :: rest -> field :: put name v rest

let merge () =
  (* A document stays as it is until others come. Mostly there is one more, and a small one. *)
  let first = ref [] and documents = ref 0 and all = ref None in
  let add (v : Bson.t) =
    match (v, !all) with
    | Document d, Some all -> List.iter (Latest.set all) d
    | Document d, None when List.is_empty !first -> incr documents; first := d
    | Document d, None when !documents = 1 && Wide.few d -> incr documents; first := List.fold_left (fun all (name, v) -> put name v all) !first d
    | Document d, None ->
      let both = Latest.make () in
      List.iter (Latest.set both) !first;
      List.iter (Latest.set both) d;
      all := Some both
    | v, _ when nothing v -> ()
    | v, _ -> refuse 40400 "$mergeObjects requires object inputs, but input %s is of type %s" (Bson.brief v) (Schema.type_name v)
  in
  { add; result = (fun () -> Document (match !all with Some all -> Latest.fields all | None -> !first)) }
