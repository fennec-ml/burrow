type system = { name : string; release : string; version : string; architecture : string }
type usage = { resident : int; addresses : int; faults : int }

external system : unit -> system = "burrow_machine_system"
external memory : unit -> int = "burrow_machine_memory"
external open_files : unit -> int = "burrow_machine_open_files"
external usage : unit -> usage = "burrow_machine_usage"

let system = system ()
let memory = memory ()
let limit = Option.fold ~none:memory ~some:(min memory) (Burrow_system.memory_limit ())
let cores = Burrow_system.processors ()

let random_numbers () =
  match Mirage_crypto_rng.default_generator () with
  | _ -> ()
  | exception Mirage_crypto_rng.No_default_generator -> Mirage_crypto_rng_unix.use_default ()

let read file = match In_channel.with_open_bin file In_channel.input_all with text -> Some text | exception Sys_error _ -> None
let lines file = Option.fold ~none:[] ~some:(String.split_on_char '\n') file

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
           ("memLimitMB", megabytes limit); ("numCores", Int (Domain.recommended_domain_count ())); ("numCoresAvailableToProcess", Int cores);
           ("cpuArch", String system.architecture) ]);
      ("os", Bson.doc [ ("type", String system.name); ("name", String (name ())); ("version", String system.release) ]);
      ("extra", Bson.doc [ ("versionString", String system.version) ]) ]
