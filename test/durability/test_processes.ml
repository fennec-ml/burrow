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

let index ?options db c name keys = Engine.ensure_index db c ~name ~keys:(d keys) ~unique:false ~sparse:false ?options

(* Several fibers write until the process is killed, and say what has returned: each time a document and a measurement. The documents are
   changed and removed later, but for every third one. *)
let writes db told =
  let c = Engine.collection db "t" and series = Engine.collection db "s" in
  index db c "n" [ ("n", i 1) ];
  (* each of them packs what another one may only have noted *)
  Catalog.some_notes := 20;
  index db c "columns" [ ("$**", Bson.str "columnstore") ] ~options:[ ("wildcardProjection", d [ ("n", i 1) ]) ];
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

(* one commit in both that is said to be safe, and nothing after it *)
let commit_in_two sw dir =
  let open_one name = Engine.open_ ~sw ~durability:Full (Filename.concat dir name) in
  let dbs = List.map open_one [ "one/db"; "two/db" ] in
  Engine.in_all dbs (fun session -> List.iter (fun db -> ignore (Engine.insert db ~tx:(session db) (Engine.collection db "t") (d [ ("_id", i 1) ]))) dbs);
  Unix.kill (Unix.getpid ()) Sys.sigkill

let child dir what =
  end_with_parent ();
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  if what = "commits in two" then commit_in_two sw dir;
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
  | "reads" ->
    let reading _ = Engine.find db ~tx:(Engine.begin_txn ~snapshot:true db) (Engine.collection db "t") all in
    ignore (List.init 20 reading);
    output_string told "reads\n";
    flush told;
    Unix.sleep 60
  | "saves one of two" ->
    let insert n = ignore (Engine.insert db (Engine.collection db "t") (d [ ("_id", i n); ("x", Bson.str (String.make 1_000_000 'x')) ])) in
    insert 1;
    Engine.sync db;
    insert 2;
    Unix.kill (Unix.getpid ()) Sys.sigkill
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

(* The place of a reader in what the processes share: the state that it reads, the number of its process, and the thread. *)
let change_places dir f =
  let file = Unix.openfile (Filename.concat dir "lock.mdb") [ O_RDWR ] 0 and place = Bytes.create 64 in
  while Unix.read file place 0 64 = 64 do
    let of_ = Int32.to_int (Bytes.get_int32_ne place 8) and reads = Bytes.get_int64_ne place 0 <> -1L in
    Option.iter
      (fun number -> Bytes.set_int32_ne place 8 (Int32.of_int number); ignore (Unix.lseek file (-64) SEEK_CUR); ignore (Unix.write file place 0 64))
      (f ~of_ ~reads)
  done;
  Unix.close file

(* In a container that is started again and again each process has the number of the one before it. *)
let%test_unit "whoever has the number of somebody dead does not have their places" =
  let dir = directory () and me = Unix.getpid () and mine = ref 0 in
  let count ~of_ ~reads = if of_ = me && reads then incr mine; None in
  let stays = spawn dir "holds" in
  wait_for "the one that stays" (fun () -> List.mem "holds" (told dir));
  let reads = spawn dir "reads" in
  wait_for "the one that reads" (fun () -> List.mem "reads" (told dir));
  kill reads;
  change_places dir (fun ~of_ ~reads:_ -> if of_ = reads then Some me else None);
  change_places dir count;
  check "they are mine now" (!mine >= 20);
  mine := 0;
  Eio_main.run (fun _ -> Eio.Switch.run (fun sw -> ignore (Engine.open_ ~sw dir); change_places dir count));
  kill stays;
  check "but for one that I need myself they are free" (!mine <= 1)

(* An image is a disk that a test can pull out and put in again. Only macOS lets everybody do that. *)
let hdiutil = "/usr/bin/hdiutil"

(* The system can still be busy with a disk. *)
let rec said ?(times = 5) program args =
  let from = Unix.open_process_args_in program (Array.of_list (program :: args)) in
  let all = In_channel.input_all from in
  if Unix.close_process_in from = WEXITED 0 then all
  else if times = 1 then fail (String.concat " " (program :: args))
  else begin Unix.sleep 1; said ~times:(times - 1) program args end

let call program args = ignore (said program args)

(* It is called by its device, which comes first in what is said of it: one that is too busy to go has left its place already. *)
let with_disk image place f =
  let all = said hdiutil [ "attach"; "-nobrowse"; "-noautoopen"; "-mountpoint"; place; image ] in
  let device = String.trim (List.hd (String.split_on_char '\t' all)) in
  (* it can say that this has failed, and be done with it a moment later *)
  let rec pull_out times =
    match call hdiutil [ "detach"; "-quiet"; "-force"; device ] with
    | () -> ()
    | exception e -> if Sys.file_exists device then if times = 1 then raise e else pull_out (times - 1)
  in
  Fun.protect ~finally:(fun () -> pull_out 6) f

(* The disk has the first two pages now, which lead to all others, and nobody has asked for those yet. *)
let give_the_first_pages dir =
  let file = Unix.openfile (Filename.concat dir "data.mdb") [ O_RDWR; O_DSYNC ] 0 in
  let pages = Bytes.create 8192 in
  check_eq "two pages" ~show:string_of_int ~expected:8192 ~got:(Unix.read file pages 0 8192);
  ignore (Unix.lseek file 0 SEEK_SET);
  ignore (Unix.write file pages 0 8192);
  Unix.close file

let make_disk image = call hdiutil [ "create"; "-quiet"; "-size"; "50m"; "-fs"; "APFS"; "-type"; "SPARSE"; image ]

let has_first db =
  let _, found = Whole.check db in
  List.exists (fun doc -> Bson.get doc "_id" = Some (i 1)) (Option.value ~default:[] (List.assoc_opt "t" found))

let%test_unit "a disk was pulled out, and is back" =
  if Sys.file_exists hdiutil then begin
    let at = Filename.concat (directory ()) in
    let place = at "disk" and image = at "all.sparseimage" and pulled_out = at "pulled out.sparseimage" in
    let db = Filename.concat place "db" in
    Unix.mkdir place 0o700;
    make_disk image;
    with_disk image place (fun () ->
        ignore (ended (spawn db "saves one of two"));
        give_the_first_pages db;
        call "/bin/cp" [ "-c"; image; pulled_out ]);
    with_disk pulled_out place (fun () -> check "what was saved is there" (has_first db))
  end

let%test_unit "of two disks with one commit only one is back" =
  if Sys.file_exists hdiutil then begin
    let dir = directory () in
    let at = Filename.concat dir in
    let on name f = with_disk (at (name ^ ".sparseimage")) (at name) f in
    let make name = Unix.mkdir (at name) 0o700; make_disk (at (name ^ ".sparseimage")) in
    List.iter make [ "one"; "two" ];
    on "one" (fun () -> on "two" (fun () -> ignore (ended (spawn dir "commits in two"))));
    on "two" (fun () -> check "it is there without the other one" (has_first (at "two/db")));
    on "one" (fun () -> check "and there as well" (has_first (at "one/db")))
  end

let () =
  match Sys.getenv_opt "BURROW_CHILD" with
  | Some args -> let n = String.rindex args ':' in child (String.sub args 0 n) (String.sub args (n + 1) (String.length args - n - 1))
  | None -> exit (run ())
