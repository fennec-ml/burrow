(* The questions of ../conformance, asked in JavaScript, and whether the keys of numbers sort there as they do. *)

let different (what, rows) = Option.map (fun why -> what ^ ": " ^ why) (Answers.differences (rows ()))

(* an [int] has 32 bits here *)
let numbers = [ "3000000000"; "-3000000000"; "1700000000000"; "2147483647"; "2.5"; {|{"$timestamp":{"t":4294967295,"i":1}}|} ]
let kept text = Burrow_core.Ejson.(to_relaxed_string (of_string text)) = text

let () =
  let wrong = List.filter_map different Answers.topics @ List.filter (fun n -> not (kept n)) numbers in
  let wrong = Option.to_list (Random_numbers.wrong 20_000) @ wrong in
  List.iter prerr_endline wrong;
  if wrong <> [] then exit 1
