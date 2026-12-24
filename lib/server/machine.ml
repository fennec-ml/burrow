type system = { name : string; release : string; version : string; architecture : string }
type usage = { resident : int; addresses : int; faults : int }

external system : unit -> system = "burrow_machine_system"
external memory : unit -> int = "burrow_machine_memory"
external open_files : unit -> int = "burrow_machine_open_files"
external usage : unit -> usage = "burrow_machine_usage"

let system = system ()
let memory = memory ()
let cores = Domain.recommended_domain_count ()

let read file = match In_channel.with_open_bin file In_channel.input_all with text -> Some text | exception Sys_error _ -> None
let lines file = Option.fold ~none:[] ~some:(String.split_on_char '\n') file

(* The group of a process may have less than all, and so may each group around that one. Linux has two ways to say it. *)
let limit_by read =
  let limits folder file path =
    let rec around path = match Filename.dirname path with up when up = path -> [ "" ] | up -> path :: around up in
    List.filter_map (fun path -> Option.bind (read (folder ^ path ^ file)) (fun text -> int_of_string_opt (String.trim text))) (around path)
  in
  let of_group line =
    match String.split_on_char ':' line with
    | [ _; ""; path ] -> limits "/sys/fs/cgroup" "/memory.max" path
    | [ _; controllers; path ] when List.mem "memory" (String.split_on_char ',' controllers) -> limits "/sys/fs/cgroup/memory" "/memory.limit_in_bytes" path
    | _ -> []
  in
  List.fold_left min memory (List.concat_map of_group (lines (read "/proc/self/cgroup")))

let limit = limit_by read

(* NAME="Alpine Linux" *)
let distribution () =
  let name line = match String.split_on_char '=' line with [ "NAME"; name ] -> Some (String.concat "" (String.split_on_char '"' name)) | _ -> None in
  List.find_map name (lines (read "/etc/os-release"))

let name () = match system.name with "Darwin" -> "Mac OS X" | name -> Option.value ~default:name (distribution ())

let host_info ask =
  let megabytes n = Bson.Int64 (Int64.of_int (n / 1024 / 1024)) in
  Answer.values
    [ ("system",
       Bson.doc
         [ ("currentTime", Answer.now ()); ("hostname", String (Status.host ask)); ("cpuAddrSize", Int Sys.word_size); ("memSizeMB", megabytes memory);
           ("memLimitMB", megabytes limit); ("numCores", Int cores); ("numCoresAvailableToProcess", Int cores); ("cpuArch", String system.architecture) ]);
      ("os", Bson.doc [ ("type", String system.name); ("name", String (name ())); ("version", String system.release) ]);
      ("extra", Bson.doc [ ("versionString", String system.version) ]) ]
