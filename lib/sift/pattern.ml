(* Regular expressions without groups and [|], as far as they mean the same here, in a browser and in a [$jsonSchema]. However
   a text is made, a match takes its length times that of the pattern: all ways are followed at once, and none is tried again. *)

type letters = { ranges : (int * int) list; negated : bool }

let has { ranges; negated } letter = List.exists (fun (low, high) -> letter >= low && letter <= high) ranges <> negated

(* A way is a place before one of the steps, or behind them all, and a bit. There are 30 of them in a number, since a browser has 32. *)
type t = {
  steps : letters array;
  taking : int array;  (* for each of the 128 letters of ASCII, the steps that take it *)
  again : int array;  (* the steps with + and * *)
  skipped : int array;  (* the steps with ? and * *)
  from_the_start : bool;
  to_the_end : bool;
}

let bits = 30
let all = (1 lsl bits) - 1

let next s at =
  let c = String.get_utf_8_uchar s at in
  (Uchar.to_int (Uchar.utf_decode_uchar c), at + Uchar.utf_decode_length c)

let of_string re =
  let n = String.length re in
  let refuse why = invalid_arg (Printf.sprintf "Sift.pattern: %s in %s" why re) in
  (* what stands behind a backslash, and one of them alone if it is a sign *)
  let escaped at =
    if at >= n then refuse "a \\ at the end";
    match re.[at] with
    | 'd' -> ([ (0x30, 0x39) ], at + 1)
    | 'w' -> ([ (0x30, 0x39); (0x41, 0x5A); (0x5F, 0x5F); (0x61, 0x7A) ], at + 1)
    | 's' -> ([ (0x09, 0x0D); (0x20, 0x20) ], at + 1)
    | ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9') as c -> refuse (Printf.sprintf "\\%c, which is not known here," c)
    | _ -> let c, after = next re at in ([ (c, c) ], after)
  in
  let one at = if re.[at] = '\\' then escaped (at + 1) else let c, after = next re at in ([ (c, c) ], after) in
  let rec members at first ranges =
    if at >= n then refuse "a [ without its ]"
    else if re.[at] = ']' && not first then (ranges, at + 1)
    else
      match one at with
      | [ (low, last) ], after when low = last && after + 1 < n && re.[after] = '-' && re.[after + 1] <> ']' -> (
        match one (after + 1) with
        | [ (high, last) ], after when high = last -> members after false ((low, high) :: ranges)
        | _ -> refuse "a range that ends in several letters")
      | several, after -> members after false (several @ ranges)
  in
  (* [{3}], [{2,}] and [{2,4}] are so many steps *)
  let times at step found =
    let close = match String.index_from_opt re at '}' with Some close -> close | None -> refuse "a { without its }" in
    let number s = match int_of_string_opt s with Some n when n >= 0 && n <= 1000 && s.[0] >= '0' && s.[0] <= '9' -> n | _ -> refuse "a { that is no number of times" in
    let rec more n step found = if n <= 0 then found else more (n - 1) step (step :: found) in
    let needed n = more n (step, false, false) found in
    let found =
      match String.split_on_char ',' (String.sub re (at + 1) (close - at - 1)) with
      | [ n ] -> needed (number n)
      | [ n; "" ] -> (step, true, true) :: needed (number n)
      | [ n; most ] -> more (number most - number n) (step, false, true) (needed (number n))
      | _ -> refuse "a { that is no number of times"
    in
    (close + 1, found)
  in
  let from_the_start = n > 0 && re.[0] = '^' in
  let rec steps at found =
    if at >= n then (List.rev found, false)
    else if at = n - 1 && re.[at] = '$' then (List.rev found, true)
    else
      let letters, at =
        match re.[at] with
        | '[' ->
          let negated = at + 1 < n && re.[at + 1] = '^' in
          let ranges, at = members (at + if negated then 2 else 1) true [] in
          ({ ranges; negated }, at)
        | '.' -> ({ ranges = [ (0x0A, 0x0A) ]; negated = true }, at + 1)
        | '\\' ->
          let ranges, at = escaped (at + 1) in
          ({ ranges; negated = false }, at)
        | ('(' | ')' | '{' | '}' | '|' | '+' | '*' | '?') as c -> refuse (Printf.sprintf "%c, which is not known here, and as a letter is \\%c," c c)
        | _ ->
          let c, at = next re at in
          ({ ranges = [ (c, c) ]; negated = false }, at)
      in
      match if at < n then re.[at] else ' ' with
      | '{' -> let at, found = times at letters found in steps at found
      | '+' -> steps (at + 1) ((letters, true, false) :: found)
      | '*' -> steps (at + 1) ((letters, true, true) :: found)
      | '?' -> steps (at + 1) ((letters, false, true) :: found)
      | _ -> steps at ((letters, false, false) :: found)
  in
  let steps, to_the_end = steps (if from_the_start then 1 else 0) [] in
  let steps = Array.of_list steps in
  let words = (Array.length steps / bits) + 1 in
  let those word holds =
    let those = ref 0 in
    Array.iteri (fun i step -> if i / bits = word && holds step then those := !those lor (1 lsl (i mod bits))) steps;
    !those
  in
  {
    steps = Array.map (fun (letters, _, _) -> letters) steps;
    taking = Array.init (128 * words) (fun i -> those (i mod words) (fun (letters, _, _) -> has letters (i / words)));
    again = Array.init words (fun word -> those word (fun (_, again, _) -> again));
    skipped = Array.init words (fun word -> those word (fun (_, _, skipped) -> skipped));
    from_the_start;
    to_the_end;
  }

let matches p s =
  let words = Array.length p.again and last = Array.length p.steps in
  let ways = Array.make words 0 in
  let taking letter word =
    if letter < 128 then p.taking.((letter * words) + word)
    else begin
      let those = ref 0 in
      for i = word * bits to min last ((word + 1) * bits) - 1 do if has p.steps.(i) letter then those := !those lor (1 lsl (i mod bits)) done;
      !those
    end
  in
  (* a way before a step that can be skipped is one behind it, too *)
  let rec with_skipped word those =
    let more = those lor ((those land p.skipped.(word)) lsl 1) land all in
    if more = those then those else with_skipped word more
  in
  (* [first]: whether there is one before the first step again. Returns whether there is any. *)
  let go_on letter ~first =
    let into_next = ref (if first then 1 else 0) and any = ref 0 in
    for word = 0 to words - 1 do
      let took = ways.(word) land taking letter word in
      let those = with_skipped word ((took lsl 1) land all lor (took land p.again.(word)) lor !into_next) in
      into_next := (took lor (those land p.skipped.(word))) lsr (bits - 1);
      ways.(word) <- those;
      any := !any lor those
    done;
    !any <> 0
  in
  let rec from at =
    let is_through = ways.(last / bits) land (1 lsl (last mod bits)) <> 0 in
    if at = String.length s then is_through
    else if is_through && not p.to_the_end then true
    else
      let c = Char.code (String.unsafe_get s at) in
      let letter, after = if c < 128 then (c, at + 1) else next s at in
      go_on letter ~first:(not p.from_the_start) && from after
  in
  ignore (go_on 0 ~first:true);
  from 0
