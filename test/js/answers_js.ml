(* The questions of ../conformance, asked in JavaScript, and whether the keys of numbers sort there as they do. *)

let different (what, rows) = Option.map (fun why -> what ^ ": " ^ why) (Answers.differences (rows ()))

(* an [int] has 32 bits here *)
let numbers = [ "3000000000"; "-3000000000"; "1700000000000"; "2147483647"; "2.5"; {|{"$timestamp":{"t":4294967295,"i":1}}|} ]
let kept text = Burrow_core.Ejson.(to_relaxed_string (of_string text)) = text

(* what every page with live data loads. More than this is a mistake or worth a thought. *)
let most = 457_500
let size = (Unix.stat "small.js").st_size

let () =
  let wrong = List.filter_map different Answers.topics @ List.filter (fun n -> not (kept n)) numbers in
  let wrong = Option.to_list (Random_numbers.wrong 20_000) @ wrong in
  let wrong = if size > most then Printf.sprintf "small.js has %d bytes, and should have at most %d" size most :: wrong else wrong in
  List.iter prerr_endline wrong;
  if wrong <> [] then exit 1
