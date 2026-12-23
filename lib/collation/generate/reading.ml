exception Unclear of string

(* The weights of a level but the first. The common one is not written each time, but how many are in a row, see Sort_key. *)
let weights level ~low ~middle ~high ~common ~wide =
  let n = String.length level in
  let byte i = Char.code level.[i] in
  let rec go i row all =
    if i >= n then if row = 0 then all else raise (Unclear "a row of common weights without an end")
    else
      let b = byte i in
      if b = middle then go (i + 1) (row + middle - low + 1) all
      else if b >= low && b <= high then
        let row = row + if b < middle then b - low + 1 else high - b + 1 in
        go (i + 1) 0 (List.init row (fun _ -> common) @ all)
      else if wide b && i + 1 < n then go (i + 2) 0 (((b lsl 8) lor byte (i + 1)) :: all)
      else go (i + 1) 0 ((b lsl 8) :: all)
  in
  List.rev (go 0 0 [])

let padded s = String.fold_left (fun w c -> (w lsl 8) lor Char.code c) 0 s lsl (8 * (4 - String.length s))

(* as it was before the scripts got other places *)
let back order p =
  let rec under = function
    | (from, by) :: rest -> let own = p - (by lsl 24) in if own >= from && Order.moved order own = p then own else under rest
    | [] -> p
  in
  under (Order.moves order)

(* The [n] primary weights of a level. What is not known at its end is a new one; one [anywhere] else in it is as long as lets those behind
   it be known. *)
let primaries ~anywhere order known level n =
  let length = String.length level in
  let rec weight lead at size =
    if at + size > length || String.length lead + size > 4 then None
    else
      let w = padded (lead ^ String.sub level at size) in
      if Hashtbl.mem known w then Some (w, at + size) else weight lead at (size + 1)
  in
  let rec go ~all_known n at lead =
    let over = lead <> "" && at < length && (level.[at] = '\003' || level.[at] = '\255') in
    let lead, at = if over then ("", at + 1) else (lead, at) in
    match if n > 0 then weight lead at 1 else None with
    | Some (w, stop) when n > 1 || stop = length -> w :: go ~all_known (n - 1) stop (begins w)
    | _ when n = 1 && lead = "" && not all_known && length - at <= 4 -> new_one n at [ length - at ]
    | _ when n > 1 && lead = "" && not all_known && anywhere -> new_one n at [ 2; 3; 1; 4 ]
    | _ -> if n = 0 && at = length then [] else raise (Unclear "the primary weights")
  and begins w = if Order.compressible (back order w) then String.make 1 (Char.chr (w lsr 24)) else ""
  and new_one n at = function
    | size :: sizes when at + size > length -> new_one n at sizes
    | size :: sizes -> (
      let w = padded (String.sub level at size) in
      match go ~all_known:true (n - 1) (at + size) (begins w) with
      | others -> Hashtbl.replace known w (); w :: others
      | exception Unclear _ -> new_one n at sizes)
    | [] -> raise (Unclear "the primary weights")
  in
  go ~all_known:false n 0 ""

(* An accent alone has a greater weight than one that belongs to a letter, and so has what differs in the third level alone. *)
let elements ~anywhere order known key =
  let p, s, t, q = match String.split_on_char '\001' key with p :: s :: t :: q -> (p, s, t, q) | _ -> raise (Unclear "a sort key without levels") in
  let read wide_s wide_t =
    let s = weights s ~low:5 ~middle:0x25 ~high:0x45 ~common:0x0500 ~wide:(fun b -> b >= 0xe4 || List.mem b wide_s) in
    let t = weights t ~low:5 ~middle:0x25 ~high:0x45 ~common:0x4500 ~wide:(fun b -> b >= 0xfc || List.mem b wide_t) in
    let q = match q with [ "" ] | [] -> [] | q :: _ -> weights q ~low:0x1c ~middle:0x8c ~high:0xfc ~common:0 ~wide:(fun _ -> false) in
    if List.length (List.filter (fun t -> t < 0xfc00) t) <> List.length s then raise (Unclear "not the same number of weights on each level");
    (primaries ~anywhere order known p (List.length (List.filter (fun s -> s < 0x8200) s)), s, t, q)
  in
  (* Which first bytes are followed by a second one depends on how many weights a language needs there. *)
  let several = [ 0x7b; 0x7c; 0x7d; 0x7e; 0x7f ] in
  let ways = [ ([], []); ([ 0xb3 ], []); ([ 0x8b ], []); ([ 4 ], []); ([], [ 0x4f ]); ([ 4 ], [ 0x4f ]); (several, []); (0x7a :: several, []) ] in
  let rec first why = function [] -> raise (Unclear why) | (s, t) :: rest -> ( try read s t with Unclear why -> first why rest) in
  let p, s, t, q = first "" ways in
  let rec join p s t q =
    match t with
    | [] -> []
    | t :: more_t ->
      let fourth, more_q = match q with [] -> (0, []) | 0 :: rest -> (0, rest) | q :: rest -> ((q lsr 8) - 0xfc, rest) in
      let third = (if t < 0x4500 then t else t - 0x4000) lor (fourth lsl 6) in
      if t >= 0xfc00 then (0, third) :: join p s more_t more_q
      else
        let second = List.hd s in
        let first, more_p = if second < 0x8200 then (back order (List.hd p), List.tl p) else (0, p) in
        (first, (second lsl 16) lor third) :: join more_p (List.tl s) more_t more_q
  in
  join p s t q
