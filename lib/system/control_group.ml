let read_file file = match In_channel.with_open_bin file In_channel.input_all with text -> Some text | exception Sys_error _ -> None

(* The least of what each of these folders says: of the group of this process, and of those around it. Linux has two ways to say it, one folder for all that is
   controlled, or one for each. *)
let least read controller ~second ~first =
  let rec around path = match Filename.dirname path with up when up = path -> [ "" ] | up -> path :: around up in
  let limits root limit path = List.filter_map (fun path -> limit (fun file -> read (root ^ path ^ "/" ^ file))) (around path) in
  let of_group line =
    match String.split_on_char ':' line with
    | [ _; ""; path ] -> limits "/sys/fs/cgroup" second path
    | [ _; controllers; path ] when List.mem controller (String.split_on_char ',' controllers) -> limits ("/sys/fs/cgroup/" ^ controller) first path
    | _ -> []
  in
  let groups = Option.fold ~none:[] ~some:(String.split_on_char '\n') (read "/proc/self/cgroup") in
  match List.concat_map of_group groups with [] -> None | one :: others -> Some (List.fold_left min one others)

(* No limit is a word, or a number that is larger than any. *)
let number text = int_of_string_opt (String.trim text)

let memory ?(read = read_file) () =
  least read "memory" ~second:(fun read -> Option.bind (read "memory.max") number) ~first:(fun read -> Option.bind (read "memory.limit_in_bytes") number)

(* so much time in each stretch of time *)
let processors ?(read = read_file) () =
  let share time each = match (time, each) with Some time, Some each when time > 0 && each > 0 -> Some (float_of_int time /. float_of_int each) | _ -> None in
  let both text = match String.split_on_char ' ' text with [ time; each ] -> share (number time) (number each) | _ -> None in
  least read "cpu"
    ~second:(fun read -> Option.bind (read "cpu.max") both)
    ~first:(fun read -> share (Option.bind (read "cpu.cfs_quota_us") number) (Option.bind (read "cpu.cfs_period_us") number))
