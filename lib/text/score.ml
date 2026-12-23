type string_ = { weight : int; length : int; whole : bool }

(* 1 + 1/2 + 1/4 ... *)
let of_times times = 2. -. ldexp 1. (1 - times)

(* The product is not rounded before it is added, which is how the last digits come out as MongoDB's. *)
let add weights strings score (string, times) =
  let { weight; length; whole } = strings.(string) in
  let part = (0.5 *. float times /. float length) +. 0.5 in
  Float.fma (weights.(weight) *. of_times times *. part) (if whole then 1.1 else 1.) score

let of_places weights strings places = List.fold_left (add weights strings) 0. places

let longest strings =
  let best = ref 0 in
  Array.iteri (fun place { length; _ } -> if length > strings.(!best).length then best := place) strings;
  !best

let places strings = function [] -> [ (longest strings, 1) ] | places -> places
