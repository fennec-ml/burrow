open Refused

let missing = Bson.Symbol "missing"

module Table = Hashtbl.Make (Bson)

let table l =
  let t = Table.create 64 in
  List.iteri (fun i v -> Pace.at i; Table.replace t v ()) l;
  t

type t = { add : Bson.t -> unit; result : unit -> Bson.t }

let nothing (v : Bson.t) = match v with Null -> true | _ -> v == missing
let or_null v = if v == missing then Bson.Null else v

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
      m.squares <- m.squares +. (off *. (x -. m.mean))
  in
  let result () : Bson.t =
    let by = if sample then m.count -. 1. else m.count in
    if by <= 0. then Null else Float (sqrt (m.squares /. by))
  in
  { add; result }

let count () =
  let n = ref 0 in
  { add = (fun _ -> incr n); result = (fun () -> Num.of_int64 (Int64.of_int !n)) }

let at_percentiles ps make size get =
  let at p = if size = 0 then Bson.Null else Bson.Float (get (Int.max 0 (Int.min (size - 1) (int_of_float (ceil (p *. float_of_int size)) - 1)))) in
  make (List.map at ps)

let percentiles ps make () =
  let all = Sorted.make Float.compare in
  let add v = match Bson.as_float v with Some f when not (Float.is_nan f) -> Sorted.add all f | _ -> () in
  { add; result = (fun () -> at_percentiles ps make (Sorted.size all) (Sorted.get all)) }

(* ---- the smallest and the largest -------------------------------------------------------- *)

let best sign () =
  let best = ref Bson.Null in
  let better v = match !best with Null -> true | b -> sign * Bson.compare v b < 0 in
  { add = (fun v -> if (not (nothing v)) && better v then best := v); result = (fun () -> !best) }

let min = best 1
let max = best (-1)

let min_n n () =
  let best = Best.make n Bson.compare in
  { add = (fun v -> if not (nothing v) then Best.add best v); result = (fun () -> Array (Best.list best)) }

(* Of numbers that are equal the last comes first here, and the first makes room for a larger one. *)
let max_n n () =
  let best = Sorted.make Bson.compare in
  let add v =
    if Sorted.size best < n then Sorted.add best v
    else
      let least = Sorted.get best 0 in
      if Bson.compare least v < 0 then begin
        Sorted.remove best least;
        Sorted.add best v
      end
  in
  let result () = let size = Sorted.size best in Bson.Array (List.init size (fun i -> Sorted.get best (size - 1 - i))) in
  { add = (fun v -> if not (nothing v) then add v); result }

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

let push () =
  let l = ref [] in
  { add = (fun v -> if v != missing then l := v :: !l); result = (fun () -> Array (List.rev !l)) }

let add_to_set () =
  let seen = Table.create 8 and l = push () in
  let add v =
    if v != missing && not (Table.mem seen v) then begin
      Table.add seen v ();
      l.add v
    end
  in
  { l with add }

let elements op f (v : Bson.t) =
  match v with
  | Array l -> List.iter f l
  | _ when v == missing -> ()
  | _ -> refuse 14 "%s takes arrays, not %s" op (Schema.type_name v)

let concat () = let all = push () in { all with add = elements "$concatArrays" all.add }
let union () = let all = add_to_set () in { all with add = elements "$setUnion" all.add }

(* in the place of the field of that name, or behind the others *)
let[@tail_mod_cons] rec put name v = function
  | [] -> [ (name, v) ]
  | (k, _) :: rest when Bson.same_name k name -> (name, v) :: rest
  | field :: rest -> field :: put name v rest

let merge () =
  (* The first document as it is, then the names and values in the order in which they came. Mostly there are two, and the second
     is small. A few names are found sooner one by one than in a table. *)
  let first = ref [] and documents = ref 0 and fields = ref [] and size = ref 0 in
  let table = lazy (let all = Hashtbl.create 64 in List.iter (fun (name, cell) -> Hashtbl.add all name cell) !fields; all) in
  let rec find name = function [] -> None | (k, cell) :: rest -> if Bson.same_name k name then Some cell else find name rest in
  let set (name, v) =
    match if !size <= Wide.narrow then find name !fields else Hashtbl.find_opt (Lazy.force table) name with
    | Some cell -> cell := v
    | None ->
      let cell = ref v in
      if !size > Wide.narrow then Hashtbl.add (Lazy.force table) name cell;
      fields := (name, cell) :: !fields;
      incr size
  in
  let add (v : Bson.t) =
    match v with
    | Document d when List.is_empty !first && List.is_empty !fields -> incr documents; first := d
    | Document d when !documents = 1 && Wide.few d -> incr documents; first := List.fold_left (fun all (name, v) -> put name v all) !first d
    | Document d ->
      List.iter set !first;
      first := [];
      List.iter set d
    | v when nothing v -> ()
    | v -> refuse 40400 "$mergeObjects requires object inputs, but input %s is of type %s" (Bson.brief v) (Schema.type_name v)
  in
  { add; result = (fun () -> Document (if List.is_empty !fields then !first else List.rev_map (fun (name, cell) -> (name, !cell)) !fields)) }
