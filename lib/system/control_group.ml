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

let%test_unit "what a process may have of the memory" =
  let limit files = memory ~read:(fun name -> List.assoc_opt name files) () in
  let expect what expected files = Hunt_unit.check_eq what ~show:(Option.fold ~none:"all" ~some:string_of_int) ~expected ~got:(limit files) in
  let version_2 path = ("/proc/self/cgroup", "0::" ^ path ^ "\n") in
  expect "nobody says anything" None [];
  expect "a container is the root of its groups" (Some 67_108_864) [ version_2 "/"; ("/sys/fs/cgroup/memory.max", "67108864\n") ];
  expect "it has no limit" None [ version_2 "/"; ("/sys/fs/cgroup/memory.max", "max\n") ];
  expect "the smallest of those around it" (Some 1_000_000)
    [ version_2 "/system.slice/burrow.service"; ("/sys/fs/cgroup/system.slice/burrow.service/memory.max", "2000000\n");
      ("/sys/fs/cgroup/system.slice/memory.max", "1000000\n"); ("/sys/fs/cgroup/memory.max", "max\n") ];
  expect "the first version of groups" (Some 5_000_000)
    [ ("/proc/self/cgroup", "12:pids:/docker/a\n4:cpu,memory:/docker/a\n1:name=systemd:/docker/a\n"); ("/sys/fs/cgroup/memory/memory.limit_in_bytes", "5000000\n") ];
  expect "which has a number for none" None [ ("/proc/self/cgroup", "4:memory:/\n"); ("/sys/fs/cgroup/memory/memory.limit_in_bytes", "9223372036854771712\n") ]

(* so much time in each stretch of time *)
let processors ?(read = read_file) () =
  let share time each = match (time, each) with Some time, Some each when time > 0 && each > 0 -> Some (float_of_int time /. float_of_int each) | _ -> None in
  let both text = match String.split_on_char ' ' text with [ time; each ] -> share (number time) (number each) | _ -> None in
  least read "cpu"
    ~second:(fun read -> Option.bind (read "cpu.max") both)
    ~first:(fun read -> share (Option.bind (read "cpu.cfs_quota_us") number) (Option.bind (read "cpu.cfs_period_us") number))

let%test_unit "what a process may have of the processors" =
  let expect what expected files =
    Hunt_unit.check_eq what ~show:(Option.fold ~none:"all" ~some:string_of_float) ~expected
      ~got:(processors ~read:(fun name -> List.assoc_opt name files) ())
  in
  let version_1 quota = [ ("/proc/self/cgroup", "5:cpu,cpuacct:/docker/a\n"); ("/sys/fs/cgroup/cpu/cpu.cfs_quota_us", quota); ("/sys/fs/cgroup/cpu/cpu.cfs_period_us", "100000\n") ] in
  expect "nobody says anything" None [];
  expect "so much time in a tenth of a second" (Some 1.5) [ ("/proc/self/cgroup", "0::/\n"); ("/sys/fs/cgroup/cpu.max", "150000 100000\n") ];
  expect "no limit" None [ ("/proc/self/cgroup", "0::/\n"); ("/sys/fs/cgroup/cpu.max", "max 100000\n") ];
  expect "the least of those around it" (Some 2.)
    [ ("/proc/self/cgroup", "0::/pods/a\n"); ("/sys/fs/cgroup/pods/a/cpu.max", "max 100000\n"); ("/sys/fs/cgroup/pods/cpu.max", "200000 100000\n"); ("/sys/fs/cgroup/cpu.max", "800000 100000\n") ];
  expect "the first version of groups" (Some 0.5) (version_1 "50000\n");
  expect "which has a number for none" None (version_1 "-1\n")
