type system = { name : string; release : string; version : string; architecture : string }
type usage = { resident : int; addresses : int; faults : int }

external system : unit -> system = "burrow_machine_system"
external memory : unit -> int = "burrow_machine_memory"
external open_files : unit -> int = "burrow_machine_open_files"
external usage : unit -> usage = "burrow_machine_usage"

let system = system ()
let memory = memory ()
let cores = Domain.recommended_domain_count ()

(* NAME="Alpine Linux" *)
let distribution () =
  let name line = match String.split_on_char '=' line with [ "NAME"; name ] -> Some (String.concat "" (String.split_on_char '"' name)) | _ -> None in
  match In_channel.with_open_bin "/etc/os-release" In_channel.input_lines with lines -> List.find_map name lines | exception Sys_error _ -> None

let name () = match system.name with "Darwin" -> "Mac OS X" | name -> Option.value ~default:name (distribution ())

let host_info ask =
  let megabytes = Bson.Int64 (Int64.of_int (memory / 1024 / 1024)) in
  Answer.values
    [ ("system",
       Bson.doc
         [ ("currentTime", Answer.now ()); ("hostname", String (Status.host ask)); ("cpuAddrSize", Int Sys.word_size); ("memSizeMB", megabytes);
           ("numCores", Int cores); ("numCoresAvailableToProcess", Int cores); ("cpuArch", String system.architecture) ]);
      ("os", Bson.doc [ ("type", String system.name); ("name", String (name ())); ("version", String system.release) ]);
      ("extra", Bson.doc [ ("versionString", String system.version) ]) ]
