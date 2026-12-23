open Query
module Places = Set.Make (Int)

(* balanced as the maps of OCaml's library are *)
type t =
  | Empty
  | Node of {
      left : t;
      key : string;
      first : int;  (* most keys have this place alone *)
      more : Places.t;
      right : t;
      height : int;
      count : int;  (* of all entries in it *)
    }

let empty = Empty
let height = function Empty -> 0 | Node n -> n.height
let size = function Empty -> 0 | Node n -> n.count

(* ---- changing ------------------------------------------------------------------------------- *)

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
  | Node n, _, _ ->
    let own = n.count - size n.left - size n.right in
    Node { n with left; right; height = 1 + Int.max (height left) (height right); count = own + size left + size right }
  | Empty, _, _ -> Empty

exception Taken

let rec put ~alone key at t =
  match t with
  | Empty -> Node { left = Empty; key; first = at; more = Places.empty; right = Empty; height = 1; count = 1 }
  | Node n -> (
    match String.compare key n.key with
    | 0 when alone -> raise_notrace Taken
    | 0 -> Node { n with first = Int.min at n.first; more = Places.add (Int.max at n.first) n.more; count = n.count + 1 }
    | c when c < 0 -> around t (put ~alone key at n.left) n.right
    | _ -> around t n.left (put ~alone key at n.right))

let add ?(alone = false) key at t = put ~alone key at t

let rec first t = match t with Node { left = Node _ as left; _ } -> first left | t -> t
let rec without_first t = match t with Node { left = Empty; right; _ } -> right | Node n -> around t (without_first n.left) n.right | Empty -> Empty

let rec remove key at t =
  match t with
  | Empty -> Empty
  | Node n -> (
    match String.compare key n.key with
    | 0 when Places.is_empty n.more -> if n.right == Empty then n.left else around (first n.right) n.left (without_first n.right)
    | 0 ->
      let first = if at = n.first then Places.min_elt n.more else n.first in
      Node { n with first; more = Places.remove (Int.max at first) n.more; count = n.count - 1 }
    | c when c < 0 -> around t (remove key at n.left) n.right
    | _ -> around t n.left (remove key at n.right))

(* ---- reading --------------------------------------------------------------------------------- *)

let rec find key = function
  | Empty -> None
  | Node n -> ( match String.compare key n.key with 0 -> Some n.first | c -> find key (if c < 0 then n.left else n.right))

let rec before key = function
  | Empty -> 0
  | Node n -> if String.compare n.key key < 0 then n.count - size n.right + before key n.right else before key n.left

let count t (scan : _ Plan.scan) =
  let range n (r : Plan.range) = n + (match r.hi with None -> size t | Some hi -> before hi t) - before r.lo t in
  List.fold_left (fun n run -> List.fold_left range n (Plan.all_ranges run)) 0 scan.runs

let iter f t (scan : _ Plan.scan) =
  let range (r : Plan.range) =
    (* [from] and [upto]: it is known already that all in here are behind the one end or before the other *)
    let rec go t ~from ~upto =
      match t with
      | Empty -> ()
      | Node n ->
        let behind = from || String.compare n.key r.lo >= 0 and before = upto || match r.hi with None -> true | Some hi -> String.compare n.key hi < 0 in
        if behind then go n.left ~from ~upto:before;
        if behind && before then (f n.first; Places.iter f n.more);
        if before then go n.right ~from:behind ~upto
    in
    go t ~from:false ~upto:false
  in
  List.iter (fun run -> List.iter range (Plan.all_ranges run)) scan.runs

(* [entry] of what is in the range, and then the [next]; [None] if nothing is. The way down to where it begins is kept as the
   nodes that follow, with the far side of each. *)
let walk t ~backwards entry (r : Plan.range) next =
  let above key = String.compare key r.lo >= 0 and below key = match r.hi with None -> true | Some hi -> String.compare key hi < 0 in
  let begins, goes_on = if backwards then (below, above) else (above, below) in
  let rec begin_in t behind =
    match t with
    | Empty -> behind
    | Node n when begins n.key -> begin_in (if backwards then n.right else n.left) (t :: behind)
    | Node n -> begin_in (if backwards then n.left else n.right) behind
  in
  let rec down t behind = match t with Empty -> behind | Node n -> down (if backwards then n.right else n.left) (t :: behind) in
  let rec others key places rest () =
    match places () with Seq.Nil -> rest () | Cons (at, places) -> Seq.Cons (entry key at, others key places rest)
  in
  let rec go behind () =
    match behind with
    | Node n :: behind when goes_on n.key ->
      let rest () = go (down (if backwards then n.left else n.right) behind) () in
      Seq.Cons (entry n.key n.first, if Places.is_empty n.more then rest else others n.key (Places.to_seq n.more) rest)
    | _ -> next ()
  in
  match begin_in t [] with Node n :: _ as begins when goes_on n.key -> Some (go begins) | _ -> None

let read scans of_place =
  let backwards = List.exists (fun (_, (s : _ Plan.scan)) -> s.backwards) scans in
  let entries entry (t, (r : Plan.run)) =
    let rec from ranges () =
      match ranges with
      | [] -> Seq.Nil
      | r :: rest -> ( match walk t ~backwards entry r (from rest) with Some found -> found () | None -> from rest ())
    in
    from (Plan.all_ranges r)
  in
  match List.concat_map (fun (t, (s : _ Plan.scan)) -> List.map (fun run -> (t, run)) s.runs) scans with
  | [ run ] -> entries (fun _ at -> of_place at) run
  | runs ->
    let compare (k, at) (l, other) = match String.compare k l with 0 -> Int.compare at other | c -> if backwards then -c else c in
    let[@tail_mod_cons] rec pairs = function a :: b :: more -> Seq.sorted_merge compare a b :: pairs more | l -> l in
    let rec merged = function [] -> Seq.empty | [ one ] -> one | several -> merged (pairs several) in
    let behind_prefix ((_, (r : Plan.run)) as run) = entries (fun key at -> (String.sub key r.prefix (String.length key - r.prefix), at)) run in
    Seq.map (fun (_, at) -> of_place at) (merged (List.map behind_prefix runs))
