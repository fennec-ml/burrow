(* Processes that a test forks and kills, and the directories that they work in. *)

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let me = Unix.getpid ()
let home = lazy (let dir = Unix.realpath (Filename.temp_dir "burrow-children" "") in at_exit (fun () -> if Unix.getpid () = me then remove dir); dir)
let directory name = let dir = Filename.concat (Lazy.force home) name in if not (Sys.file_exists dir) then Unix.mkdir dir 0o700; dir

let end_with_parent () = ignore (Thread.create (fun () -> while Unix.getppid () = me do Unix.sleepf 0.1 done; Unix._exit 3) ())

let fork f =
  let seed = Random.bits () in
  match Unix.fork () with
  | 0 ->
    Random.init seed;
    end_with_parent ();
    Unix._exit (match f () with () -> 0 | exception e -> Printf.eprintf "%s\n%!" (Printexc.to_string e); 1)
  | pid -> pid

(* Until it is gone some of its threads go on, and one that begins to write then would keep the record to itself for ever. *)
let kill pid = Recorder.at_rest (fun () -> Unix.kill pid Sys.sigkill; ignore (Unix.waitpid [] pid))

let wait_for what f =
  let limit = Unix.gettimeofday () +. 120. in
  while not (f ()) do if Unix.gettimeofday () > limit then failwith ("it takes too long: " ^ what); Unix.sleepf 0.0005 done

let is_killed = function Unix.WSIGNALED s when s = Sys.sigkill -> true | WEXITED 0 -> false | _ -> failwith "one ended by itself, and not well"

(* On a busy machine a process does not go on for a while, wherever it is just then. *)
let hold_up pid = Unix.kill pid Sys.sigstop; Unix.sleepf (Random.float 0.03); Unix.kill pid Sys.sigcont

(* One of each kind goes on until it is killed, which another one follows. In the end all of them are killed. *)
let some_die begin_ kinds ~moments ~times =
  let processes = ref (List.map (fun kind -> (begin_ kind, kind)) kinds) in
  let without pid = let kind = List.assoc pid !processes in processes := List.remove_assoc pid !processes; kind in
  Fun.protect ~finally:(fun () -> List.iter (fun (pid, _) -> kill pid) !processes) @@ fun () ->
  for _ = 1 to times do
    Unix.sleepf (Random.float 0.03);
    if Random.bool () then hold_up (fst (Recorder.pick !processes));
    let what, file = Recorder.pick moments in
    Recorder.kill what file;
    wait_for "the moment" Recorder.killed;
    let pid, status = Unix.waitpid [] (-1) in
    let kind = without pid in
    if not (is_killed status) then failwith "one ended by itself";
    processes := (begin_ kind, kind) :: !processes
  done;
  Unix.sleepf (Random.float 0.03)
