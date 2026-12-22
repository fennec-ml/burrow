(* The questions of ../conformance, asked in JavaScript. A browser does not know time zones by name unless a program gives it some. *)

let zoned (r : Answers.row) = List.mem "Europe" (String.split_on_char '"' (String.map (function '/' -> '"' | c -> c) r.asked))

let different (what, rows) =
  Option.map (fun why -> what ^ ": " ^ why) (Answers.differences (List.filter (fun r -> not (zoned r)) (rows ())))

(* what every page with live data loads: 96 KB when compressed. More than this is a mistake or worth a thought. *)
let most = 300_000
let size = (Unix.stat "small.js").st_size

let () =
  let wrong = List.filter_map different Answers.all in
  let wrong = if size > most then Printf.sprintf "small.js has %d bytes, and should have at most %d" size most :: wrong else wrong in
  List.iter prerr_endline wrong;
  if wrong <> [] then exit 1
