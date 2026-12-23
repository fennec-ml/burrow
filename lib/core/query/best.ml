(* The numbers lie side by side, where the values are all over the memory. *)
let sort ~prefix compare items =
  let items = Array.of_list items in
  let prefixes = Array.map prefix items in
  let in_order i j =
    let p : int = prefixes.(i) and q = prefixes.(j) in
    if p < q then -1 else if p > q then 1 else compare items.(i) items.(j)
  in
  List.map (Array.get items) (List.stable_sort in_order (List.init (Array.length items) Fun.id))

(* The [best] are in order. The [fresh] ones came after that, the latest first; once there are as many of them as wanted they are
   put in order with the others, and nothing is taken any more that does not go before the last of all these. *)
type 'a t = {
  later : bool;
  most : int;
  prefix : 'a -> int;
  compare : 'a -> 'a -> int;
  mutable best : 'a list;
  mutable fresh : 'a list;
  mutable waiting : int;
  mutable last : 'a option;
}

let make ?(later = false) ?(prefix = Fun.const 0) most compare = { later; most; prefix; compare; best = []; fresh = []; waiting = 0; last = None }

(* Documents often come by in the order that is asked for, or in the opposite one, and a look tells. *)
let in_order t fresh =
  let rec goes ~equal = function a :: (b :: _ as rest) -> (match t.compare a b with 0 -> equal | c -> c < 0) && goes ~equal rest | _ -> true in
  let as_equals, other = if t.later then (fresh, List.rev fresh) else (List.rev fresh, fresh) in
  if goes ~equal:true as_equals then as_equals
  else if goes ~equal:false other then other
  else sort ~prefix:t.prefix t.compare as_equals

(* the first so many of both; of equals those of [a] go first *)
let[@tail_mod_cons] rec merged t most a b =
  match (a, b) with
  | _ when most = 0 -> []
  | l, [] | [], l -> if List.compare_length_with l most <= 0 then l else List.filteri (fun i _ -> i < most) l
  | x :: a', y :: b' -> if t.compare x y <= 0 then x :: merged t (most - 1) a' b else y :: merged t (most - 1) a b'

let list t =
  if t.waiting > 0 then begin
    let fresh = in_order t t.fresh in
    t.best <- (if t.later then merged t t.most fresh t.best else merged t t.most t.best fresh);
    t.fresh <- [];
    t.waiting <- 0;
    if t.most < max_int then t.last <- List.nth_opt t.best (t.most - 1)
  end;
  t.best

let add t x =
  let late = match t.last with None -> false | Some last -> ( match t.compare x last with 0 -> not t.later | c -> c > 0) in
  if not late then begin
    t.fresh <- x :: t.fresh;
    t.waiting <- t.waiting + 1;
    if t.waiting >= t.most then ignore (list t)
  end
