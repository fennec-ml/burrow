(* $score, $rankFusion and $scoreFusion. *)
open Support

let after part text = let n = String.length part in if String.starts_with ~prefix:part text then Some (String.sub text n (String.length text - n)) else None

(* What replaces makes of each place in a text where it finds something, and what comes behind that place. *)
let replaced find text =
  let b = Buffer.create 256 in
  let rec go = function
    | "" -> Buffer.contents b
    | rest -> (
      match find rest with
      | Some (instead, rest) -> Buffer.add_string b instead; go rest
      | None -> Buffer.add_char b rest.[0]; go (String.sub rest 1 (String.length rest - 1)))
  in
  go text

(* A mongod names the types that can be there in no order, finds out some mistakes only when it begins to run, and recommends Atlas and its documentation. *)
let alike answer =
  let types rest =
    let sorted rest =
      let at = String.index rest ']' in
      let types = List.map String.trim (String.split_on_char ',' (String.sub rest 0 at)) in
      (String.concat ", " (List.sort String.compare types), String.sub rest at (String.length rest - at))
    in
    Option.map (fun rest -> let types, rest = sorted rest in ("types: " ^ types, rest)) (after "expected types '[" rest)
  in
  let nothing what rest = Option.map (fun rest -> ("", rest)) (after what rest) in
  let late = nothing "Executor error during aggregate command on namespace: fusion.c :: caused by :: " in
  let more rest = Option.map (fun _ -> ("\"}", "")) (after " Check out https://" rest) in
  let one rest = List.find_map (fun find -> find rest) [ types; late; more ] in
  if Option.is_some (after {|{"error":{"$numberInt":"31082"}|} answer) then "Atlas" else replaced one answer

let%test_unit "as a real mongod answers" = as_recorded ~alike "fusion"
