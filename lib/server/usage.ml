type t = { resident : int; virtual_ : int; faults : int }

let heap () = (Gc.quick_stat ()).heap_words * (Sys.word_size / 8)

(* "VmRSS:	    1234 kB" *)
let kilobytes name line =
  if not (String.starts_with ~prefix:name line) then None
  else List.find_map int_of_string_opt (String.split_on_char ' ' (String.map (function '\t' -> ' ' | c -> c) line))

(* The faults are the twelfth word, and the second one is the name of the program, which can have spaces in it. *)
let faults () =
  let line = In_channel.with_open_bin "/proc/self/stat" In_channel.input_all in
  let from = String.rindex line ')' + 2 in
  let after_the_name = String.split_on_char ' ' (String.sub line from (String.length line - from)) in
  Option.value ~default:0 (Option.bind (List.nth_opt after_the_name 9) int_of_string_opt)

let now () =
  match In_channel.with_open_bin "/proc/self/status" In_channel.input_lines with
  | lines ->
    let bytes name = 1024 * Option.value ~default:0 (List.find_map (kilobytes name) lines) in
    { resident = bytes "VmRSS:"; virtual_ = bytes "VmSize:"; faults = faults () }
  | exception Sys_error _ -> { resident = heap (); virtual_ = heap (); faults = 0 }
