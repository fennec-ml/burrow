open Refused
open Term

let compile op (regex : Bson.t) (options : Bson.t) =
  let regex =
    match regex with
    | String pattern -> Some (pattern, "")
    | Regex { pattern; options } -> Some (pattern, options)
    | v -> if nothing v then None else needs 51105 op "a string or a regular expression as 'regex'" v
  in
  let given = match options with String o -> Some o | v -> if nothing v then None else needs 51106 op "a string as options" v in
  Option.map
    (fun (pattern, own) ->
      if own <> "" && given <> None then refuse 51107 "%s has options twice" op;
      let options = Option.value ~default:own given in
      if String.contains options '\000' then refuse 51110 "%s has a null byte in its options" op;
      try Pattern.compile ~options pattern with Refused (51091, why) -> refuse 51111 "%s: %s" op why)
    regex

let check_input op s = if not (Text.is_valid s) then Text.broken 51156 op

(* Each match begins where the one before it ends, or a character later if that one was empty. *)
let all_matches ~at_end pattern s =
  let n = String.length s in
  let rec go i from found =
    Pace.at i;
    if from > n || (from = n && n > 0 && not at_end) then List.rev found
    else
      match Pattern.exec pattern ~from s with
      | None -> List.rev found
      | Some groups ->
        let first, last = groups.(0) in
        go (i + 1) (if last > first then last else Text.next s last) (groups :: found)
  in
  go 0 0 []

(* [counted] characters are before the byte [from], which is where another match begins, or where the text does *)
let found s ~from ~counted groups =
  Pace.step ();
  let text = function -1, _ -> Bson.Null | a, b -> str (String.sub s a (b - a)) in
  let first = fst groups.(0) in
  let index = counted + Text.points ~from s first in
  let captures = List.tl (List.map text (Array.to_list groups)) in
  ((first, index), Bson.Document [ ("match", text groups.(0)); ("idx", int index); ("captures", Array captures) ])

let all_found s matches =
  snd (List.fold_left_map (fun (from, counted) groups -> found s ~from ~counted groups) (0, 0) matches)

let search answer c =
  let parts = named c ~not_object:51103 ~unknown:31024 [ "input"; "regex"; "options" ] in
  let input = need c 31022 "input" parts in
  let regex = need c 31023 "regex" parts and options = part_or missing "options" parts in
  let pattern = once c [ regex; options ] (fun env -> let regex = value env regex in compile c.op regex (value env options)) in
  Computed
    (fun env ->
      let input = value env input in
      match (input, pattern env) with
      | String s, Some pattern -> check_input c.op s; answer (Some (pattern, s))
      | String _, None -> answer None
      | v, _ when nothing v -> answer None
      | v, _ -> needs 51104 c.op "a string as 'input'" v)

let find : string -> (call -> t) option = function
  | "$regexMatch" -> Some (search (function Some (p, s) -> bool (Pattern.matches p s) | None -> bool false))
  | "$regexFind" ->
    let first p s = match Pattern.exec p ~from:0 s with Some groups -> snd (found s ~from:0 ~counted:0 groups) | None -> Bson.Null in
    Some (search (function Some (p, s) -> first p s | None -> Null))
  | "$regexFindAll" -> Some (search (function Some (p, s) -> Array (all_found s (all_matches ~at_end:false p s)) | None -> Array []))
  | _ -> None
