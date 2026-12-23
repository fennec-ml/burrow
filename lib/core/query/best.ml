(* The latest comes first in [kept], which is without order until there are twice as many as wanted. One sort then drops half
   of them, and nothing is taken any more that does not go before the last of the others. *)
type 'a t = {
  later : bool;
  most : int;
  prefix : 'a -> int;
  compare : 'a -> 'a -> int;
  mutable kept : 'a list;
  mutable size : int;
  mutable last : 'a option;
}

let make ?(later = false) ?(prefix = Fun.const 0) most compare = { later; most; prefix; compare; kept = []; size = 0; last = None }

let list t =
  let sorted = Merge_sort.by ~prefix:t.prefix t.compare (Array.of_list (if t.later then t.kept else List.rev t.kept)) in
  let best = Array.to_list (if t.size <= t.most then sorted else Array.sub sorted 0 t.most) in
  let from_last = List.rev best in
  t.kept <- (if t.later then best else from_last);
  if t.size >= t.most then begin
    t.size <- t.most;
    t.last <- Some (List.hd from_last)
  end;
  best

let add t x =
  let late = match t.last with None -> false | Some last -> ( match t.compare x last with 0 -> not t.later | c -> c > 0) in
  if not late then begin
    t.kept <- x :: t.kept;
    t.size <- t.size + 1;
    if t.size / 2 >= t.most then ignore (list t)
  end
