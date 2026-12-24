open Support

let connects port =
  let s = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Fun.protect
    ~finally:(fun () -> Unix.close s)
    (fun () -> match Unix.connect s (ADDR_INET (Unix.inet_addr_loopback, port)) with () -> true | exception Unix.Unix_error _ -> false)

let port_of uri = Scanf.sscanf uri "mongodb://127.0.0.1:%d/" Fun.id

let gone port =
  let rec go n = n > 0 && (not (connects port) || (Unix.sleepf 0.02; go (n - 1))) in
  go 250

let count dir f =
  let server = Mongod.start ~dir () in
  Fun.protect
    ~finally:(fun () -> Mongod.stop server)
    (fun () ->
      within @@ fun _ ->
      Eio.Switch.run @@ fun sw ->
      let c = Burrow_db.(collection (connect ~sw (Mongod.uri ~db:"kept" server)) "c") in
      f c;
      Burrow_db.count c (d []))

let%test_unit "a temporary one runs, and is gone when it stops" =
  need_mongod ();
  let port = Mongod.with_ (fun server -> let port = port_of (Mongod.uri server) in check "runs" (connects port); port) in
  check "stopped" (gone port)

let%test_unit "one with a directory keeps its data, and can start again" =
  need_mongod ();
  let dir = Filename.temp_dir "mongod-kept" "" in
  check_eq "first" ~expected:1 ~got:(count dir (fun c -> ignore (Burrow_db.insert c (d []))));
  check_eq "again" ~expected:2 ~got:(count dir (fun c -> ignore (Burrow_db.insert c (d []))));
  ignore (Sys.command ("rm -r " ^ Filename.quote dir))

let%test_unit "one that cannot start says why" =
  need_mongod ();
  let taken = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  Unix.bind taken (ADDR_INET (Unix.inet_addr_loopback, 0));
  Unix.listen taken 1;
  let port = match Unix.getsockname taken with ADDR_INET (_, p) -> p | ADDR_UNIX _ -> assert false in
  check_raises "with its log" (function Failure why -> contains why "did not start" && contains why "in use" | _ -> false) (fun () -> Mongod.start ~port ());
  Unix.close taken

let%test_unit "it does not outlive a program that is killed, and leaves no files" =
  need_mongod ();
  let read, write = Unix.pipe ~cloexec:true () in
  let child = Filename.concat (Filename.dirname Sys.executable_name) "orphan.exe" and dir = Filename.temp_dir "orphan" "" in
  let others = List.filter (fun v -> not (String.starts_with ~prefix:"TMPDIR=" v)) (Array.to_list (Unix.environment ())) in
  let pid = Unix.create_process_env child [| child |] (Array.of_list (("TMPDIR=" ^ dir) :: others)) Unix.stdin write Unix.stderr in
  Unix.close write;
  let port = port_of (In_channel.input_line (Unix.in_channel_of_descr read) |> Option.get) in
  check "runs" (connects port);
  Unix.kill pid Sys.sigkill;
  wait pid;
  check "ends with it" (gone port);
  let rec is_empty n = Sys.readdir dir = [||] || (n > 0 && (Unix.sleepf 0.02; is_empty (n - 1))) in
  check "and so do its files" (is_empty 1500);
  Unix.rmdir dir
