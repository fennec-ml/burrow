let say fmt = Printf.printf (fmt ^^ "\n%!")

(* Nobody is to be kept waiting for the terminal, or the pipe, that the first process was given. *)
let detach () =
  ignore (Unix.setsid ());
  let nowhere = Unix.openfile "/dev/null" [ O_RDWR ] 0 in
  List.iter (Unix.dup2 nowhere) [ Unix.stdin; Unix.stdout; Unix.stderr ];
  Unix.close nowhere

let rec wait pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> wait pid

let run serve =
  say "about to fork child process, waiting until server is ready for connections.";
  let hear, tell = Unix.pipe ~cloexec:true () in
  match Unix.fork () with
  | 0 ->
    Unix.close hear;
    detach ();
    let ready () = ignore (Unix.write_substring tell "." 0 1); Unix.close tell in
    serve ~ready
  | pid ->
    Unix.close tell;
    say "forked process: %d" pid;
    if Unix.read hear (Bytes.create 1) 0 1 = 1 then begin say "child process started successfully, parent exiting"; 0 end
    else begin
      let code = match wait pid with WEXITED code -> code | WSIGNALED n | WSTOPPED n -> 128 + abs n in
      say "ERROR: child process failed, exited with %d" code;
      say "To see additional information in this output, start without the \"--fork\" option.";
      code
    end
