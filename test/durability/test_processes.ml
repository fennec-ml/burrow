(* Processes that are killed, alone and beside others that go on. Nothing that a write has returned for is lost, whatever the
   durability; nobody waits for the dead; and the database is whole. *)
include Hunt_unit

let d = Bson.doc
let i = Bson.int
let all = d []

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let directory () =
  let dir = Filename.temp_dir "burrow-processes" "" in
  let me = Unix.getpid () in
  at_exit (fun () -> if Unix.getpid () = me then remove dir);
  dir

(* ---- the other processes ------------------------------------------------------------------------------------------------ *)

(* this program again *)
let spawn dir what =
  let args = String.concat ":" [ dir; what ] in
  Unix.create_process_env Sys.executable_name [| Sys.executable_name |] (Array.append (Unix.environment ()) [| "BURROW_CHILD=" ^ args |]) Unix.stdin Unix.stdout Unix.stderr

let rec ended pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> ended pid
let kill pid = Unix.kill pid Sys.sigkill; ignore (ended pid)

let index db c = Engine.ensure_index db c ~name:"n" ~keys:(d [ ("n", i 1) ]) ~unique:false ~sparse:false

(* Several fibers write until the process is killed, and say what has returned: each time a document and a measurement. The documents are
   changed and removed later, but for every third one. *)
let writes db told =
  let c = Engine.collection db "t" and series = Engine.collection db "s" in
  index db c;
  Engine.create_collection db series ~kind:(Kind.series ~meta:"of" "at") ();
  let me = Unix.getpid () in
  let fiber f () =
    let rec go n =
      let id n = Bson.str (Printf.sprintf "%d-%d-%d" me f n) in
      let doc = d [ ("_id", id n); ("n", i n); ("x", Bson.str (String.make (1 + (n * 37 mod 900)) 'x')) ] in
      if n mod 7 = 0 then begin
        let tx = Engine.begin_txn db in
        ignore (Engine.insert db ~tx c doc);
        ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ ("_id", id (n - 1)) ]) (d [ ("$set", d [ ("n", i (-n)) ]) ]));
        Engine.commit_txn db tx
      end
      else ignore (Engine.insert db c doc);
      ignore (Engine.insert db series (d [ ("at", Bson.Date (Int64.of_int (1000 * n))); ("of", i f); ("_id", id n) ]));
      if n mod 3 = 0 then begin
        output_string told (Printf.sprintf "%d-%d-%d\n" me f n);
        flush told
      end;
      if n mod 3 <> 0 && n > 10 then ignore (Engine.remove db c (d [ ("_id", id (n - (n mod 3) - 2)) ]));
      go (n + 1)
    in
    go 1
  in
  Eio.Fiber.all (List.init 5 fiber)

(* it ends with the test, however that ends *)
let end_with_parent () =
  let parent = Unix.getppid () in
  ignore (Thread.create (fun () -> while Unix.getppid () = parent do Unix.sleepf 0.1 done; Unix._exit 3) ())

let child dir what =
  end_with_parent ();
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let durability = match what with "full" -> Store.Full | "none" -> No_sync | _ -> Relaxed in
  let db = Engine.open_ ~sw ~durability dir in
  Engine.keep_log db (Some Oplog.usual);
  let told = open_out_gen [ Open_append; Open_creat ] 0o600 (Filename.concat dir "told") in
  match what with
  | "opens" -> Engine.close db
  | "holds" ->
    ignore (Engine.insert db ~tx:(Engine.begin_txn db) (Engine.collection db "t") (d [ ("_id", Bson.str "never") ]));
    output_string told "holds\n";
    flush told;
    Unix.sleep 60
  | _ -> writes db told

let told dir = match In_channel.with_open_bin (Filename.concat dir "told") In_channel.input_all with s -> String.split_on_char '\n' s | exception Sys_error _ -> []

let wait_for what f =
  let limit = Unix.gettimeofday () +. 120. in
  while not (f ()) do if Unix.gettimeofday () > limit then fail ("it takes too long: " ^ what); Unix.sleepf 0.002 done

let check_all dir =
  let _, found = Whole.check dir in
  let there_in name =
    let there = Hashtbl.create 1000 in
    List.iter (fun doc -> Hashtbl.replace there (Bson.get doc "_id") ()) (Option.value ~default:[] (List.assoc_opt name found));
    fun id -> if not (Hashtbl.mem there (Some (Bson.str id))) then fail (id ^ " is not there in " ^ name)
  in
  (* the last line may be cut off *)
  let whole = match List.rev (told dir) with _ :: rest -> rest | [] -> [] in
  List.iter (fun name -> List.iter (there_in name) whole) [ "t"; "s" ];
  List.length whole

(* ---- the tests ------------------------------------------------------------------------------------------------------------- *)

let%test_unit "killed again and again" =
  let dir = directory () in
  let before = ref 0 in
  List.iter
    (fun what ->
      let pid = spawn dir what in
      (* where each waits for the disk, that can be slow *)
      let enough = if what = "full" then 10 else 40 in
      wait_for "the writes" (fun () -> List.compare_length_with (told dir) (!before + enough) > 0);
      kill pid;
      before := check_all dir)
    [ "relaxed"; "full"; "none"; "relaxed"; "none"; "full" ]

let%test_unit "some are killed while others go on" =
  let dir = directory () in
  let kinds = [| "relaxed"; "relaxed"; "full"; "none" |] in
  let pids = Array.map (spawn dir) kinds in
  for n = 1 to 12 do
    let so_far = List.length (told dir) in
    wait_for "the others" (fun () -> List.compare_length_with (told dir) (so_far + 30) > 0);
    let k = n mod Array.length pids in
    kill pids.(k);
    pids.(k) <- spawn dir kinds.(k)
  done;
  Array.iter kill pids;
  ignore (check_all dir)

(* What is shared belongs to the time since the system was started. Without its name, the next one to open the database has
   to think that the power has failed since. *)
let start_system_anew dir =
  let file = Unix.openfile (Filename.concat dir "sync.mdb") [ O_WRONLY ] 0 in
  ignore (Unix.write file (Bytes.make 80 '\000') 0 80);
  Unix.close file

let%test_unit "killed while they open it after a power failure" =
  let dir = directory () in
  Random.init 1;
  (* what this one tells of is on the disk *)
  let pid = spawn dir "full" in
  wait_for "the writes" (fun () -> List.compare_length_with (told dir) 40 > 0);
  kill pid;
  ignore (check_all dir);
  let count () = List.length (Option.get (List.assoc_opt "t" (snd (Whole.check dir)))) in
  start_system_anew dir;
  let saved = count () in
  for _ = 1 to 25 do
    start_system_anew dir;
    let pids = List.init 3 (fun _ -> spawn dir "opens") in
    Unix.sleepf (Random.float 0.03);
    List.iteri (fun k pid -> if k < 2 then kill pid) pids;
    check "the third one opens it" (ended (List.nth pids 2) = WEXITED 0);
    check_eq "what was saved is there" ~show:string_of_int ~expected:saved ~got:(count ())
  done

let%test_unit "nobody waits for a transaction of the dead" =
  let dir = directory () in
  Eio_main.run (fun _ ->
      Eio.Switch.run (fun sw ->
          let db = Engine.open_ ~sw ~durability:Relaxed dir in
          let c = Engine.collection db "t" in
          let insert n = ignore (Engine.insert db c (d [ ("_id", i n) ])) in
          insert 1;
          let pid = spawn dir "holds" in
          wait_for "the other one" (fun () -> List.mem "holds" (told dir));
          let gone = Eio.Fiber.fork_promise ~sw (fun () -> Eio_unix.sleep 0.05; kill pid) in
          insert 2;
          check "it waited as long as the other one lived" (Eio.Promise.is_resolved gone);
          insert 3;
          check_eq "what the dead one wrote is not there" ~show:string_of_int ~expected:3 ~got:(Engine.count db c all);
          Engine.close db));
  ignore (Whole.check dir)

let () =
  match Sys.getenv_opt "BURROW_CHILD" with
  | Some args -> let n = String.rindex args ':' in child (String.sub args 0 n) (String.sub args (n + 1) (String.length args - n - 1))
  | None -> exit (run ())
