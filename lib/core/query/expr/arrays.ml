open Refused
open Term

let rec drop n l = match l with _ :: rest when n > 0 -> drop (n - 1) rest | l -> l
let[@tail_mod_cons] rec take n l = match l with x :: rest when n > 0 -> x :: take (n - 1) rest | _ -> []

(* ---- elements by their place ------------------------------------------------------------ *)

let at i l =
  let i = if i < 0 then List.length l + i else i in
  if i < 0 then missing else match drop i l with v :: _ -> v | [] -> missing

let element op a i =
  let l = elements 28689 op a in
  at (small 28690 op "a place" i) l

let slice c =
  let terms = between 2 3 c in
  let array = List.hd terms and place = List.nth terms 1 and size = List.nth_opt terms 2 in
  combine c terms (fun env ->
      let cut l from n = Bson.Array (take n (drop (if from < 0 then List.length l + from else from) l)) in
      let a = value env array in
      let n = value env place in
      if nothing a || nothing n then Null
      else
        let l = elements 28724 c.op a in
        let n = small 28725 c.op "a place or a size" n in
        match Option.map (value env) size with
        | None -> if n < 0 then cut l n (-n) else cut l 0 n
        | Some v when nothing v -> Null
        | Some v ->
          let size = small 28727 c.op "a size" v in
          if size <= 0 then needs 28729 c.op "a positive size" v;
          cut l n size)

let index_of c =
  let terms = List.map (seen c) (between 2 4 c) in
  let within, others = (List.hd terms, List.tl terms) in
  let code = if is_constant within && not (List.for_all is_constant others) then 50809 else 40090 in
  let array = once c [ within ] (fun env -> match value env within with v when nothing v -> None | v -> Some (elements code c.op v)) in
  combine c terms (fun env ->
      match array env with
      | None -> Null
      | Some l ->
        let from, until = bounds c ~wrong:9711600 ~negative:9711601 env (List.tl others) in
        let wanted = value env (List.hd others) in
        let rec go i = function x :: rest when i < until -> if compare x wanted = 0 then i else go (i + 1) rest | _ -> -1 in
        int (go from (drop from l)))

(* ---- all of them -------------------------------------------------------------------------- *)

let concat op env terms = match joined 28664 op env terms with l -> Pace.after (List.length l); Bson.Array l | exception Exit -> Null

let is_in c =
  let v, l = two c in
  let form = Operator (c.op, [ v; l ]) in
  let v = seen c v and l = seen c l in
  let all env = elements 40081 c.op (value env l) in
  if is_constant l then
    (* the list is known by now, and nothing is counted there any more *)
    let is_one = prepared [ l ] (fun env -> Fold.among (all env)) and env = nowhere () in
    map ~form c (fun v -> let is_one = is_one env in bool (v != missing && is_one v)) v
  else combine ~form c [ v; l ] (fun env -> let v = value env v in bool (List.exists (fun x -> compare v x = 0) (all env)))

(* the bytes that so many numbers take in MongoDB *)
let of_numbers n = (16. *. n) +. 40.

let range c =
  let terms = between 2 3 c in
  let first = List.hd terms and last = List.nth terms 1 and step = Option.value ~default:(Constant (Int 1)) (List.nth_opt terms 2) in
  let number code v = small code c.op "whole numbers of 32 bits" v in
  combine c terms (fun env ->
      let from = value env first in
      let until = value env last in
      let from = number 34443 from in
      let until = number 34445 until in
      let step = number 34447 (value env step) in
      if step = 0 then refuse 34449 "%s in steps of 0" c.op;
      (* floats, since the distance can take more than the 32 bits of an int in JavaScript *)
      let size = Float.ceil ((float_of_int until -. float_of_int from) /. float_of_int step) in
      if of_numbers size > float_of_int room then refuse 146 "%s would have %.0f numbers" c.op size;
      let rec down i l = Pace.at i; if i < 0 then l else down (i - 1) (int (from + (i * step)) :: l) in
      Array (down (int_of_float size - 1) []))

let zip c =
  let longest = ref false in
  let read name (v : Bson.t) =
    let terms code = List.map (build c) (elements code c.op v) in
    match (name, v) with
    | "inputs", _ -> terms 34461
    | "defaults", _ -> terms 34462
    | _, Bool b -> longest := b; []
    | _ -> needs 34463 c.op "a bool as 'useLongestLength'" v
  in
  let parts = named_by read c ~not_object:34460 ~unknown:34464 [ "inputs"; "useLongestLength"; "defaults" ] in
  let terms name = Option.value ~default:[] (part name parts) in
  let inputs = terms "inputs" and defaults = terms "defaults" and longest = !longest in
  if inputs = [] then refuse 34465 "%s has no arrays" c.op;
  if defaults <> [] && not longest then refuse 34466 "%s has 'defaults' only with 'useLongestLength'" c.op;
  if defaults <> [] && List.compare_lengths defaults inputs <> 0 then refuse 34467 "%s needs as many 'defaults' as 'inputs'" c.op;
  let others = if defaults = [] then List.map (fun _ -> Constant Bson.Null) inputs else many defaults and inputs = many inputs in
  let[@tail_mod_cons] rec row env lists others =
    match (lists, others) with
    | l :: lists, other :: others ->
      let v = match l with v :: _ -> v | [] -> value env other in
      if v == missing then row env lists others else v :: row env lists others
    | _ -> []
  in
  let is_over = if longest then List.for_all List.is_empty else List.exists List.is_empty in
  let[@tail_mod_cons] rec rows env lists =
    if is_over lists then []
    else
      let () = turn env in
      let first = row env lists others in
      Bson.Array first :: rows env (List.map (function _ :: l -> l | [] -> []) lists)
  in
  let list env t = match value env t with v when nothing v -> raise_notrace Exit | v -> elements 34468 c.op v in
  opaque (fun env -> match List.map (list env) inputs with lists -> Array (rows env lists) | exception Exit -> Null)

(* ---- in order ------------------------------------------------------------------------------ *)

(* the parts of an operator that sorts, and in which order it does *)
let ordered c ~not_object ~unknown names =
  let compile = Element_order.compile ?collation:(collation c) in
  let order = ref (compile (Bson.Int 1)) in
  let read name e = if name = "sortBy" then (order := compile e; Constant e) else build c e in
  let parts = named_by read c ~not_object ~unknown ("sortBy" :: names) in
  (parts, !order)

let sort c =
  let parts, order = ordered c ~not_object:2942500 ~unknown:2942501 [ "input" ] in
  let input = need c 2942502 "input" parts in
  ignore (need c 2942503 "sortBy" parts);
  opaque (fun env -> match value env input with v when nothing v -> Null | v -> Array (Element_order.sort order (elements 2942504 c.op v)))

(* the first element, also among those that are equal *)
let foremost ~not_object ~unknown ~no_input ~no_list turn c =
  let parts, order = ordered c ~not_object ~unknown [ "input" ] in
  let input = need c no_input "input" parts and order = turn order in
  opaque
    (fun env ->
      match value env input with
      | v when nothing v -> Null
      | v -> ( match Element_order.sort order (elements no_list c.op v) with v :: _ -> v | [] -> Null))

let so_many ~not_object ~unknown ~no_n ~no_input ~no_list ~wrong_n ~negative_n which c =
  let parts, order = ordered c ~not_object ~unknown [ "input"; "n" ] in
  let n = need c no_n "n" parts in
  let input = need c no_input "input" parts in
  opaque
    (fun env ->
      let v = value env input in
      let n = value env n in
      if nothing v || nothing n then Null
      else
        match Num.to_int64 n with
        | None -> needs wrong_n c.op "a whole number as 'n'" n
        | Some size ->
          let l = elements no_list c.op v in
          if size < 0L then needs negative_n c.op "a positive 'n'" n;
          Array (which (Int64.to_int (min size 0x3fffffffL)) (Element_order.sort order l)))

let find : string -> (call -> t) option = function
  | "$size" -> Some (unary (fun op v -> int (List.length (elements 17124 op v))))
  | "$isArray" -> Some (unary (fun _ v -> bool (match v with Array _ -> true | _ -> false)))
  | "$arrayElemAt" -> Some (binary_or_null element)
  | "$first" -> Some (unary_or_null (fun op v -> at 0 (elements 28689 op v)))
  | "$last" -> Some (unary_or_null (fun op v -> at (-1) (elements 28689 op v)))
  | "$slice" -> Some slice
  | "$indexOfArray" -> Some index_of
  | "$concatArrays" -> Some (nary In_order concat)
  | "$reverseArray" -> Some (unary_or_null (fun op v -> Array (List.rev (elements 34435 op v))))
  | "$in" -> Some is_in
  | "$range" -> Some range
  | "$zip" -> Some zip
  | "$sortArray" -> Some sort
  | "$top" -> Some (foremost ~not_object:7212113 ~unknown:7212114 ~no_input:7212115 ~no_list:721213 Fun.id)
  | "$bottom" -> Some (foremost ~not_object:7212122 ~unknown:7212123 ~no_input:7212124 ~no_list:721217 Element_order.reverse)
  | "$topN" ->
    Some (so_many ~not_object:721218 ~unknown:721219 ~no_n:7212110 ~no_input:7212111 ~no_list:721211 ~wrong_n:721210 ~negative_n:721212 take)
  | "$bottomN" ->
    let last n l = drop (List.length l - n) l in
    Some (so_many ~not_object:7212117 ~unknown:7212118 ~no_n:7212119 ~no_input:7212120 ~no_list:721215 ~wrong_n:721214 ~negative_n:721216 last)
  | _ -> None
