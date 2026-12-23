type t = (string * Path.t * int) list

let direction (v : Bson.t) =
  match Bson.as_float v with
  | Some 1. -> 1
  | Some -1. -> -1
  | Some _ -> Refused.refuse 15975 "$sort key ordering must be 1 (for ascending) or -1 (for descending)"
  | None -> Refused.refuse 15974 "Illegal key in $sort specification: %s" (Bson.to_string v)

let compile (spec : Bson.t) =
  match spec with
  | Document keys ->
    List.map
      (fun (name, v) ->
        if name = "" || Bson.is_operator_key name then Refused.refuse 16410 "bad sort key: %s" name;
        (name, Path.parse name, direction v))
      keys
  | _ -> Refused.refuse 15973 "the $sort key specification must be an object"

let fields t = List.map (fun (name, _, dir) -> (name, dir)) t

let empty = Path.empty

(* nothing else sorts before null but MinKey *)
let compare_keys a b =
  if a == empty then if b == empty then 0 else if b = Bson.Min_key then 1 else -1
  else if b == empty then if a = Bson.Min_key then -1 else 1
  else Bson.compare a b

let key path dir doc =
  let best = ref None in
  Path.keys path doc (fun v ->
      let v = Option.value ~default:Bson.Null v in
      match !best with Some b when dir * compare_keys v b >= 0 -> () | _ -> best := Some v);
  Option.value ~default:Bson.Null !best

let keys t doc = List.map (fun (_, path, dir) -> (key path dir doc, dir < 0)) t

let rec compare t a b =
  match t with
  | [] -> 0
  | (_, path, dir) :: rest -> ( match compare_keys (key path dir a) (key path dir b) with 0 -> compare rest a b | c -> dir * c)

(* the keys of every document are taken out once *)
let keyed t doc x = (List.map (fun (_, path, dir) -> key path dir (doc x)) t, x)

let compare_keyed t (a, _) (b, _) =
  let rec go t a b =
    match (t, a, b) with
    | (_, _, dir) :: t, x :: a, y :: b -> ( match compare_keys x y with 0 -> go t a b | c -> dir * c)
    | _ -> 0
  in
  go t a b

(* The best [limit] so far, unordered until there are twice as many. Every other document then costs one comparison, or is
   dropped with half of the rest in one sort. *)
let top t limit doc xs =
  let compare = compare_keyed t in
  let shorten l = List.filteri (fun i _ -> i < limit) (List.stable_sort compare (List.rev l)) in
  let worst = ref None and kept = ref [] and n = ref 0 in
  Seq.iter
    (fun x ->
      let x = keyed t doc x in
      match !worst with
      | Some w when compare x w >= 0 -> ()
      | _ ->
        kept := x :: !kept;
        incr n;
        if !n >= 2 * limit then begin
          let best = shorten !kept in
          kept := List.rev best;
          n := limit;
          worst := Some (List.hd !kept)
        end)
    xs;
  List.map snd (shorten !kept)

let sort_by ?limit t doc xs =
  match (t, limit) with
  | _, Some 0 -> []
  | [], None -> List.of_seq xs
  | [], Some n -> List.of_seq (Seq.take n xs)
  | _, Some n when n < max_int / 2 -> top t n doc xs
  | _ -> List.of_seq (Seq.map (keyed t doc) xs) |> List.stable_sort (compare_keyed t) |> List.map snd

let sort ?limit t docs = if t = [] && limit = None then docs else sort_by ?limit t Fun.id (List.to_seq docs)
