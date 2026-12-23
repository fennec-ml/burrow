open Query
module Places = Set.Make (Int)

(* balanced as the maps of OCaml's library are *)
type t =
  | Empty
  | Node of { left : t; key : string; places : Places.t; right : t; height : int; count : int  (** of all entries in it *) }

let empty = Empty
let height = function Empty -> 0 | Node n -> n.height
let size = function Empty -> 0 | Node n -> n.count

(* ---- changing ------------------------------------------------------------------------------- *)

let node left key places right ~own =
  Node { left; key; places; right; height = 1 + Int.max (height left) (height right); count = own + size left + size right }

(* the entries of a node between other children, of which one may be higher than it should *)
let rec around t left right =
  match (t, left, right) with
  | Node _, Node l, _ when l.height > height right + 2 -> (
    match l.right with
    | Node middle when middle.height > height l.left -> around l.right (around left l.left middle.left) (around t middle.right right)
    | _ -> around left l.left (around t l.right right))
  | Node _, _, Node r when r.height > height left + 2 -> (
    match r.left with
    | Node middle when middle.height > height r.right -> around r.left (around t left middle.left) (around right middle.right r.right)
    | _ -> around right (around t left r.left) r.right)
  | Node n, _, _ -> node left n.key n.places right ~own:(n.count - size n.left - size n.right)
  | Empty, _, _ -> Empty

let rec add key at t =
  match t with
  | Empty -> node Empty key (Places.singleton at) Empty ~own:1
  | Node n -> (
    match String.compare key n.key with
    | 0 -> Node { n with places = Places.add at n.places; count = n.count + 1 }
    | c when c < 0 -> around t (add key at n.left) n.right
    | _ -> around t n.left (add key at n.right))

let rec first t = match t with Node { left = Node _ as left; _ } -> first left | t -> t
let rec without_first t = match t with Node { left = Empty; right; _ } -> right | Node n -> around t (without_first n.left) n.right | Empty -> Empty

let rec remove key at t =
  match t with
  | Empty -> Empty
  | Node n -> (
    match String.compare key n.key with
    | 0 ->
      let places = Places.remove at n.places in
      if not (Places.is_empty places) then Node { n with places; count = n.count - 1 }
      else if n.right = Empty then n.left
      else around (first n.right) n.left (without_first n.right)
    | c when c < 0 -> around t (remove key at n.left) n.right
    | _ -> around t n.left (remove key at n.right))

(* ---- reading --------------------------------------------------------------------------------- *)

let rec find key = function
  | Empty -> None
  | Node n -> ( match String.compare key n.key with 0 -> Places.min_elt_opt n.places | c -> find key (if c < 0 then n.left else n.right))

let rec before key = function
  | Empty -> 0
  | Node n -> if String.compare n.key key < 0 then n.count - size n.right + before key n.right else before key n.left

let count t (scan : _ Plan.scan) =
  let range n (r : Plan.range) = n + (match r.hi with None -> size t | Some hi -> before hi t) - before r.lo t in
  List.fold_left (fun n run -> List.fold_left range n (Plan.all_ranges run)) 0 scan.runs

(* The way down to where a range begins: the nodes that come next, and behind each its far side. *)
let walk t ~backwards (r : Plan.range) =
  let above key = String.compare key r.lo >= 0 and below key = match r.hi with None -> true | Some hi -> String.compare key hi < 0 in
  let begins, goes_on = if backwards then (below, above) else (above, below) in
  let rec down inside t next =
    match t with
    | Empty -> next
    | Node { left; right; key; _ } ->
      let near, far = if backwards then (right, left) else (left, right) in
      if inside key then down inside near (t :: next) else down inside far next
  in
  let rec go next () =
    match next with
    | Node n :: next when goes_on n.key -> Seq.Cons ((n.key, n.places), go (down (fun _ -> true) (if backwards then n.left else n.right) next))
    | _ -> Seq.Nil
  in
  fun () -> go (down begins t []) ()

let read scans =
  let backwards = List.exists (fun (_, (s : _ Plan.scan)) -> s.backwards) scans in
  let entries (t, (r : Plan.run)) = Seq.concat_map (walk t ~backwards) (List.to_seq (Plan.all_ranges r)) in
  match List.concat_map (fun (t, (s : _ Plan.scan)) -> List.map (fun run -> (t, run)) s.runs) scans with
  | [ run ] -> Seq.concat_map (fun (_, places) -> Places.to_seq places) (entries run)
  | runs ->
    let behind_prefix ((_, (r : Plan.run)) as run) =
      let one (key, places) = let rest = String.sub key r.prefix (String.length key - r.prefix) in Seq.map (fun at -> (rest, at)) (Places.to_seq places) in
      Seq.concat_map one (entries run)
    in
    let compare (k, at) (l, other) = match String.compare k l with 0 -> Int.compare at other | c -> if backwards then -c else c in
    let rec pairs = function a :: b :: more -> Seq.sorted_merge compare a b :: pairs more | l -> l in
    let rec merged = function [] -> Seq.empty | [ one ] -> one | several -> merged (pairs several) in
    Seq.map snd (merged (List.map behind_prefix runs))
