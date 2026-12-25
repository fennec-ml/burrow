(* What an administrator does for a database, and asks about its size. *)

open Support

let documents = l [ d [ ("_id", i 2); ("x", s "zwei") ]; d [ ("_id", i 1); ("x", s "eins") ]; d [ ("_id", i 3) ] ]
let index name = d [ ("key", d [ (name, i 1) ]); ("name", s name) ]
let fill run = ignore (run [ ("insert", s "a"); ("documents", documents) ]); ignore (run [ ("createIndexes", s "a"); ("indexes", l [ index "x" ]) ])

(* an entry of the index is missing *)
let damage dir =
  let open Burrow in
  let store = Store.open_ ~durability:No_sync (Filename.concat dir "data/t") in
  let txn = Store.begin_write store in
  let table = Store.db txn "entries:1" in
  let (key, _), _ = Option.get (Seq.uncons (Store.entries_of txn table Store.everything)) in
  ignore (Store.del txn table key);
  ignore (Store.commit txn);
  Store.close store

let with_commands_of dir f = with_server ~dir (fun server -> f (fun command -> Client.run (server.connect ()) ~db:"t" command))

let%test_unit "an index that lost an entry is found and repaired" =
  let dir = directory () in
  let with_commands f = with_commands_of dir f in
  with_commands fill;
  damage dir;
  with_commands (fun run ->
      let found = run [ ("validate", s "a") ] in
      is "it is not sound" "valid" no found;
      is "and why" "errors" (l [ s "x: missing entries: 1" ]) found;
      is "only that one" "indexDetails._id_.valid" yes found;
      let repaired = run [ ("validate", s "a"); ("repair", yes) ] in
      is "repaired" "repaired" yes repaired;
      is "and looked at again" "valid" yes repaired;
      is "all entries" "keysPerIndex" (d [ ("_id_", i 3); ("x", i 3) ]) repaired;
      is "nothing is left to do" "repaired" no (run [ ("validate", s "a"); ("repair", yes) ]));
  damage dir;
  with_commands (fun run ->
      is "all made anew" "nIndexes" (i 2) (run [ ("reIndex", s "a") ]);
      is "and sound" "valid" yes (run [ ("validate", s "a") ]);
      refused 26 (fun () -> run [ ("reIndex", s "none") ]))

(* for MongoDB each term of a document is an entry *)
let%test_unit "a text index, too" =
  Burrow_text.install ();
  let dir = directory () in
  let with_commands f = with_commands_of dir f in
  let mail id text = d [ ("_id", i id); ("x", s text) ] in
  with_commands (fun run ->
      ignore (run [ ("insert", s "a"); ("documents", l [ mail 1 "green tea"; mail 2 "the"; mail 3 "coffee and tea" ]) ]);
      ignore (run [ ("createIndexes", s "a"); ("indexes", l [ d [ ("key", d [ ("x", s "text") ]); ("name", s "words") ] ]) ]);
      let found = run [ ("validate", s "a") ] in
      is "it is sound" "valid" yes found;
      is "all terms" "keysPerIndex" (d [ ("_id_", i 3); ("words", i 4) ]) found;
      is "several of one document" "indexDetails.words.isMultikey" yes found);
  damage dir;
  with_commands (fun run ->
      is "one without words is not missing" "errors" (l [ s "words: documents that are not in it as they are: 2" ]) (run [ ("validate", s "a") ]);
      is "repaired" "keysPerIndex.words" (i 4) (run [ ("validate", s "a"); ("repair", yes) ]);
      is "and sound" "valid" yes (run [ ("validate", s "a") ]))

let%test_unit "a member of a replica set does not rebuild" =
  with_server ~replica_set:(Burrow_server.replica_set "rs") (fun server ->
      let run = Client.run (server.connect ()) ~db:"t" in
      fill run;
      refused 72 (fun () -> run [ ("validate", s "a"); ("repair", yes) ]);
      refused 20 (fun () -> run [ ("reIndex", s "a") ]);
      refused 20 (fun () -> run [ ("compact", s "a") ]);
      is "unless it is told to" "bytesFreed" (i 0) (run [ ("compact", s "a"); ("force", yes) ]))

let%test_unit "locked against writes" =
  with_server (fun server ->
      let client db = Client.run (server.connect ()) ~db in
      let admin = client "admin" and run = client "t" and other = client "t" in
      let insert n = [ ("insert", s "a"); ("documents", l [ d [ ("_id", i n) ] ]) ] and long n = Bson.Int64 n in
      fill run;
      refused 20 (fun () -> admin [ ("fsyncUnlock", i 1) ]);
      is "without a lock" "numFiles" (i 1) (admin [ ("fsync", i 1) ]);
      is "locked" "lockCount" (long 1L) (admin [ ("fsync", i 1); ("lock", yes) ]);
      is "twice" "lockCount" (long 2L) (admin [ ("fsync", i 1); ("lock", yes) ]);
      is "is told" "fsyncLock" yes (admin [ ("currentOp", i 1) ]);
      is "one can read" "n" (i 3) (run [ ("count", s "a") ]);
      refused 50 (fun () -> run (insert 4 @ [ ("maxTimeMS", i 30) ]));
      refused 50 (fun () -> client "new" (insert 4 @ [ ("maxTimeMS", i 30) ]));
      let late, set_late = Eio.Promise.create () in
      Eio.Switch.run (fun sw ->
          Eio.Fiber.fork ~sw (fun () -> ignore (other (insert 5)); Eio.Promise.resolve set_late ());
          is "once is not enough" "lockCount" (long 1L) (admin [ ("fsyncUnlock", i 1) ]);
          is "nothing came in" "n" (i 3) (run [ ("count", s "a") ]);
          check "the other one waits" (not (Eio.Promise.is_resolved late));
          is "over" "lockCount" (long 0L) (admin [ ("fsyncUnlock", i 1) ]);
          Eio.Promise.await late);
      is "and is through" "n" (i 4) (run [ ("count", s "a") ]);
      is "nothing is told of it" "fsyncLock" Bson.Null (admin [ ("currentOp", i 1) ]))

(* what mongod 8.3.3 says of the same collections *)
let%test_unit "the fingerprints of a database are those of a mongod" =
  with_server (fun server ->
      let run = Client.run (server.connect ()) ~db:"k_hash" in
      ignore (run [ ("insert", s "a"); ("documents", documents) ]);
      ignore (run [ ("create", s "empty") ]);
      ignore (run [ ("create", s "cap"); ("capped", yes); ("size", i 10_000) ]);
      ignore (run [ ("insert", s "cap"); ("documents", l [ d [ ("_id", i 5) ]; d [ ("_id", i 4) ] ]) ]);
      ignore (run [ ("create", s "ck"); ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes) ]) ]);
      ignore (run [ ("insert", s "ck"); ("documents", l [ d [ ("_id", i 2) ]; d [ ("_id", i 1) ] ]) ]);
      ignore (run [ ("create", s "v"); ("viewOn", s "a"); ("pipeline", l []) ]);
      let all = run [ ("dbHash", i 1) ] in
      List.iter
        (fun (name, hash) -> check_eq name ~show:Bson.to_string ~expected:(s hash) ~got:(Option.get (Bson.get (get "collections" all) name)))
        [ ("a", "b64968d4fb5cb9d0b3110bd44c65d0d7"); ("cap", "95367546245fc6ca739a1e0b7ce181b9"); ("ck", "64258d12ae15fcc412284d681e8eef12");
          ("empty", "d41d8cd98f00b204e9800998ecf8427e"); ("system.views", "6f4034a63b6844d2b2ef40b9739a4395") ];
      is "all together" "md5" (s "ac932242a8f7ad3ea632cccbdd1ee5f0") all;
      is "in the order in which they came" "capped" (l [ s "cap" ]) all;
      is "those that are asked for" "collections" (d [ ("a", s "b64968d4fb5cb9d0b3110bd44c65d0d7") ]) (run [ ("dbHash", i 1); ("collections", l [ s "a" ]) ]))

let%test_unit "what runs for too long is found and ended" =
  with_server (fun server ->
      let client db = Client.run (server.connect ()) ~db in
      let admin = client "admin" and worker = client "t" in
      let many = d [ ("$range", l [ i 0; i 10_000 ]) ] in
      let endless = List.concat_map (fun name -> [ d [ ("$set", d [ (name, many) ]) ]; d [ ("$unwind", s ("$" ^ name)) ] ]) [ "a"; "b"; "c" ] in
      let long = [ ("aggregate", s "a"); ("pipeline", l (endless @ [ d [ ("$count", s "n") ] ])); ("cursor", d []); ("comment", s "endless") ] in
      fill (client "t");
      let rec op () =
        match get "inprog" (admin [ ("currentOp", i 1); ("command.comment", s "endless") ]) with
        | Array [ found ] -> found
        | _ -> Eio_unix.sleep 0.001; op ()
      in
      let kill () =
        let found = op () in
        is "where" "ns" (s "t.a") found;
        is "is ended" "info" (s "attempting to kill op") (admin [ ("killOp", i 1); ("op", get "opid" found) ])
      in
      Eio.Fiber.both (fun () -> refused 11601 (fun () -> worker long)) kill;
      check "nothing is left of it" (get "inprog" (admin [ ("currentOp", i 1); ("command.comment", s "endless") ]) = l []);
      is "and its connection goes on" "n" (i 3) (worker [ ("count", s "a") ]))

(* ---- sizes ----------------------------------------------------------------------------------------------- *)

let%test_unit "how much a part of a collection weighs" =
  with_client @@ fun _ run ->
  let doc n = d [ ("_id", i n); ("a", i (n mod 10)); ("b", s "text") ] in
  let each = String.length (Burrow_core.Codec.encode (doc 1)) in
  ignore (run [ ("insert", s "c"); ("documents", l (List.init 100 doc)) ]);
  ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1); ("b", i 1) ]); ("name", s "a_b") ] ]) ]);
  let long n = Bson.Int64 (Int64.of_int n) in
  let weighs what n more =
    let answer = run (("dataSize", s "t.c") :: more) in
    is what "numObjects" (long n) answer;
    is what "size" (long (n * each)) answer;
    answer
  in
  is "counted" "estimate" no (weighs "all" 100 []);
  let between min max = [ ("min", d min); ("max", d max) ] in
  ignore (weighs "by the index, whose other fields begin with their first" 20 (("keyPattern", d [ ("a", i 1) ]) :: between [ ("a", i 3) ] [ ("a", i 5) ]));
  ignore (weighs "by the _id" 7 (between [ ("_id", i 3) ] [ ("_id", i 10) ]));
  is "until it is enough" "maxReached" yes (weighs "and one" 11 [ ("maxObjects", i 10) ]);
  List.iter
    (fun (code, more) -> refused code (fun () -> run (("dataSize", s "t.c") :: more)))
    [ (96, between [ ("b", i 1) ] [ ("b", i 2) ]); (2, [ ("min", d [ ("a", i 1) ]) ]); (2, [ ("max", d [ ("a", i 1) ]) ]); (16634, between [ ("a", i 1) ] [ ("b", i 1) ]) ];
  is "one that is not there" "size" (long 0) (run [ ("dataSize", s "t.none") ]);
  refused 73 (fun () -> run [ ("dataSize", s "c") ])

let%test_unit "the sizes of a database are those of its collections" =
  with_client @@ fun _ run ->
  fill run;
  ignore (run [ ("create", s "v"); ("viewOn", s "a"); ("pipeline", l []) ]);
  ignore (run [ ("create", s "log"); ("capped", yes); ("size", i 4096) ]);
  let long n = Bson.Int64 (Int64.of_int n) and all = run [ ("dbStats", i 1); ("freeStorage", i 1) ] in
  let is_ path n = is "of the database" path (long n) all in
  is_ "collections" 3 (* and the one that the views are in *);
  is_ "views" 1;
  is_ "objects" 4;
  is_ "indexes" 4;
  let weight name = match get "size" (run [ ("collStats", s name) ]) with Bson.Int n -> n | _ -> fail "no size" in
  is "their weight" "dataSize" (Float (float_of_int (weight "a" + weight "log" + weight "system.views"))) all;
  let number path = match get path all with Bson.Float n -> n | _ -> fail (path ^ " is no number") in
  check "on a disk" (0. < number "fsUsedSize" && number "fsUsedSize" < number "fsTotalSize" && number "freeStorageSize" >= 0.);
  is "the _id of a capped one takes room" "nindexes" (i 1) (run [ ("collStats", s "log") ]);
  is "of one that is not there" "count" (i 0) (run [ ("collStats", s "none") ]);
  refused 166 (fun () -> run [ ("collStats", s "v") ])

let%test_unit "how long the commands of a collection take, once somebody has asked" =
  with_client @@ fun _ run ->
  fill run;
  let stats part = List.hd (batch (run [ ("aggregate", s "a"); ("pipeline", l [ d [ ("$collStats", d [ (part, d []) ]) ] ]); ("cursor", d []) ])) in
  let long n = Bson.Int64 n in
  is "nobody has" "latencyStats.reads.ops" (long 0L) (stats "latencyStats");
  ignore (run [ ("find", s "a") ]);
  ignore (run [ ("delete", s "a"); ("deletes", l [ d [ ("q", d [ ("_id", i 1) ]); ("limit", i 1) ] ]) ]);
  let after = stats "latencyStats" in
  is "the find and who asked" "latencyStats.reads.ops" (long 2L) after;
  is "the delete" "latencyStats.writes.ops" (long 1L) after;
  is "whole collections were read" "queryExecStats.collectionScans" (d [ ("total", long 1L); ("nonTailable", long 1L) ]) (stats "queryExecStats")

let%test_unit "a view of what is known of a collection" =
  with_client @@ fun _ run ->
  fill run;
  let view name stages = ignore (run [ ("create", s name); ("viewOn", s "a"); ("pipeline", l stages) ]) in
  let names = [ d [ ("$indexStats", d []) ]; d [ ("$project", d [ ("name", i 1) ]) ] ] in
  view "size" [ d [ ("$collStats", d [ ("count", d []) ]) ] ];
  view "names" names;
  let there = List.length (batch (run [ ("listIndexes", s "a") ])) in
  is "its size" "ns" (s "t.a") (List.hd (batch (run [ ("find", s "size") ])));
  is "one for each index" "n" (i there) (run [ ("count", s "names") ]);
  is "with stages of its own" "name" (s "_id_") (List.hd (batch (run [ ("aggregate", s "names"); ("pipeline", l [ d [ ("$sort", d [ ("name", i 1) ]) ] ]); ("cursor", d []) ])));
  ignore (run [ ("aggregate", s "names"); ("pipeline", l [ d [ ("$out", s "written") ] ]); ("cursor", d []) ]);
  is "written" "n" (i there) (run [ ("count", s "written") ])

let%test_unit "what a process may have of the memory" =
  let limit files = Burrow_system__.Control_group.memory ~read:(fun name -> List.assoc_opt name files) () in
  let expect what expected files = check_eq what ~show:(Option.fold ~none:"all" ~some:string_of_int) ~expected ~got:(limit files) in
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

let%test_unit "what a process may have of the processors" =
  let expect what expected files =
    check_eq what ~show:(Option.fold ~none:"all" ~some:string_of_float) ~expected
      ~got:(Burrow_system__.Control_group.processors ~read:(fun name -> List.assoc_opt name files) ())
  in
  let version_1 quota = [ ("/proc/self/cgroup", "5:cpu,cpuacct:/docker/a\n"); ("/sys/fs/cgroup/cpu/cpu.cfs_quota_us", quota); ("/sys/fs/cgroup/cpu/cpu.cfs_period_us", "100000\n") ] in
  expect "nobody says anything" None [];
  expect "so much time in a tenth of a second" (Some 1.5) [ ("/proc/self/cgroup", "0::/\n"); ("/sys/fs/cgroup/cpu.max", "150000 100000\n") ];
  expect "no limit" None [ ("/proc/self/cgroup", "0::/\n"); ("/sys/fs/cgroup/cpu.max", "max 100000\n") ];
  expect "the least of those around it" (Some 2.)
    [ ("/proc/self/cgroup", "0::/pods/a\n"); ("/sys/fs/cgroup/pods/a/cpu.max", "max 100000\n"); ("/sys/fs/cgroup/pods/cpu.max", "200000 100000\n"); ("/sys/fs/cgroup/cpu.max", "800000 100000\n") ];
  expect "the first version of groups" (Some 0.5) (version_1 "50000\n");
  expect "which has a number for none" None (version_1 "-1\n")

let%test_unit "the machine" =
  with_client @@ fun _ run ->
  let host = run [ ("hostInfo", i 1) ] in
  check "its name and its memory" (match (get "os.type" host, get "system.memSizeMB" host, get "system.memLimitMB" host) with String ("Darwin" | "Linux"), Int64 n, Int64 limit -> n >= limit && limit > 256L | _ -> false);
  let memory = run [ ("serverStatus", i 1) ] in
  check "what it takes of that" (match (get "mem.resident" memory, get "mem.virtual" memory) with Int r, Int v -> 0 < r && r < v | _ -> false);
  is "no connections to others" "totalInUse" (i 0) (run [ ("connPoolStats", i 1) ])
