open Support
module Engine = Burrow.Engine
module Databases = Burrow.Databases

let with_set ?log f = with_server ?log ~replica_set:(Burrow_server.replica_set "rs") (fun server -> f server (fun ?(db = "t") command -> Client.run (server.connect ()) ~db command))
let query ?(more = []) selector = (("find", s "oplog.rs") :: ("filter", d selector) :: more : (string * Bson.t) list)
let newest = [ ("sort", d [ ("$natural", i (-1)) ]); ("limit", i 1) ]
let time entry = match get "ts" entry with Timestamp { t; i } -> Burrow.Clock.make t i | _ -> fail "an entry without a time"

(* without what is another each time *)
let told entry =
  let rec plain = function
    | Bson.Document fields -> Bson.Document (List.filter_map (fun (name, v) -> if List.mem name [ "ui"; "ts"; "t"; "wall"; "lsid"; "txnNumber" ] then None else Some (name, plain v)) fields)
    | Array l -> Array (List.map plain l)
    | v -> v
  in
  Bson.to_string (plain entry)

let documents ids = l (List.map (fun id -> d [ ("_id", id) ]) ids)

let%test_unit "what each write leaves, in the words of MongoDB" =
  with_set (fun _ run ->
      let newest_time () = get "cursor.firstBatch.0.ts" (run ~db:"local" (query [] ~more:newest)) in
      let leaves entries command =
        let before = newest_time () in
        ignore (run command);
        let found = batch (run ~db:"local" (query [ ("ts", d [ ("$gt", before) ]) ])) in
        check_eq (Bson.to_string (d command)) ~show:(String.concat "\n") ~expected:(List.map (fun e -> Bson.to_string (d e)) entries) ~got:(List.map told found);
        check "their times rise" (List.sort_uniq Int.compare (List.map time found) = List.map time found)
      in
      let v2 = ("v", Bson.Int64 2L) and on_id = ("idIndex", d [ ("v", i 2); ("key", d [ ("_id", i 1) ]); ("name", s "_id_") ]) in
      let entry op ns o more = [ ("op", s op); ("ns", s ns); ("o", d o) ] @ more @ [ v2 ] in
      let of_id op id o = d [ ("op", s op); ("ns", s "t.c"); ("o", d o); ("o2", d [ ("_id", i id) ]) ] in
      let update id u = [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d u); ("upsert", yes) ] ]) ] in
      ignore (run [ ("insert", s "other"); ("documents", documents [ i 1 ]) ]);
      leaves [ entry "c" "t.$cmd" [ ("create", s "c"); on_id ] []; entry "i" "t.c" [ ("_id", i 1) ] [ ("o2", d [ ("_id", i 1) ]) ] ]
        [ ("insert", s "c"); ("documents", documents [ i 1 ]) ];
      leaves [ entry "c" "admin.$cmd" [ ("applyOps", l [ of_id "i" 2 [ ("_id", i 2) ]; of_id "i" 3 [ ("_id", i 3) ] ]) ] [] ]
        [ ("insert", s "c"); ("documents", documents [ i 2; i 3 ]) ];
      leaves [ entry "u" "t.c" [ ("$v", i 2); ("diff", d [ ("i", d [ ("a", i 1) ]) ]) ] [ ("o2", d [ ("_id", i 1) ]) ] ] (update 1 [ ("$set", d [ ("a", i 1) ]) ]);
      leaves [ entry "u" "t.c" [ ("_id", i 1); ("b", i 1) ] [ ("o2", d [ ("_id", i 1) ]) ] ] (update 1 [ ("b", i 1) ]);
      leaves [ entry "i" "t.c" [ ("_id", i 9); ("u", i 1) ] [ ("o2", d [ ("_id", i 9) ]) ] ] (update 9 [ ("$set", d [ ("u", i 1) ]) ]);
      leaves [ entry "d" "t.c" [ ("_id", i 2) ] [] ] [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("_id", i 2) ]); ("limit", i 1) ] ]) ];
      let index = [ ("key", d [ ("a", i 1) ]); ("name", s "a_1") ] in
      leaves [ entry "c" "t.$cmd" (("createIndexes", s "c") :: ("v", i 2) :: index) [] ] [ ("createIndexes", s "c"); ("indexes", l [ d index ]) ];
      leaves [ entry "c" "t.$cmd" [ ("dropIndexes", s "c"); ("index", s "a_1") ] [] ] [ ("dropIndexes", s "c"); ("index", s "a_1") ];
      leaves [ entry "c" "t.$cmd" [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []) ] [] ] [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []) ];
      leaves [ entry "c" "t.$cmd" [ ("drop", s "c") ] [] ] [ ("drop", s "c") ])

let%test_unit "what a client does in a transaction is one entry, whatever its databases" =
  with_set (fun _ run ->
      let x = session () and named name = d [ ("v", i 2); ("key", d [ (String.sub name 0 1, i 1) ]); ("name", s name) ] in
      let insert db name id = run ~db [ ("insert", s name); ("documents", documents [ i id ]) ] in
      ignore (insert "b" "c" 1);
      ignore (run ~db:"other" [ ("insert", s "c"); ("documents", documents [ i 1 ]) ]);
      let before = get "cursor.firstBatch.0.ts" (run ~db:"local" (query [] ~more:newest)) in
      let statement ?(first_ = false) db command = ignore (run ~db (command @ (if first_ then first else next) x 1)) in
      statement ~first_:true "b" [ ("insert", s "c"); ("documents", documents [ i 2 ]) ];
      statement "a" [ ("createIndexes", s "new"); ("indexes", l (List.map named [ "x_1"; "y_1" ])) ];
      statement "b" [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("_id", i 1) ]); ("limit", i 1) ] ]) ];
      statement "a" [ ("insert", s "new"); ("documents", documents [ i 7 ]) ];
      ignore (insert "other" "c" 2);
      statement "admin" commit;
      let entries = batch (run ~db:"local" (query [ ("ts", d [ ("$gt", before) ]); ("ns", s "admin.$cmd") ])) in
      let entry op ns o more = d ([ ("op", s op); ("ns", s ns); ("o", d o) ] @ more) in
      let on_id = d [ ("v", i 2); ("key", d [ ("_id", i 1) ]); ("name", s "_id_") ] in
      let index name = entry "c" "a.$cmd" (("createIndexes", s "new") :: Bson.fields (named name)) [] in
      let its =
        [ entry "c" "a.$cmd" [ ("create", s "new"); ("idIndex", on_id) ] []; index "x_1"; index "y_1";
          entry "i" "a.new" [ ("_id", i 7) ] [ ("o2", d [ ("_id", i 7) ]) ];
          entry "i" "b.c" [ ("_id", i 2) ] [ ("o2", d [ ("_id", i 2) ]) ]; entry "d" "b.c" [ ("_id", i 1) ] [] ]
      in
      let expected = Bson.to_string (d [ ("op", s "c"); ("ns", s "admin.$cmd"); ("o", d [ ("applyOps", l its) ]); ("v", Int64 2L) ]) in
      check_eq "all of it, database by database" ~show:(String.concat "\n") ~expected:[ expected ] ~got:(List.map told entries);
      is "and whose it is" "lsid.id" (get "id" x) (List.hd entries);
      is "and which" "txnNumber" (Int64 1L) (List.hd entries))

(* A program that is interrupted goes on behind the last entry that it has seen. *)
let%test_unit "who follows it hears of all databases, of each write once" =
  with_set (fun server run ->
      let clock = Eio.Stdenv.clock server.env and rounds = 40 in
      let last () = get "cursor.firstBatch.0.ts" (run ~db:"local" (query [] ~more:newest)) in
      ignore (run [ ("insert", s "c"); ("documents", documents [ s "first" ]) ]);
      let write db () =
        for n = 1 to rounds do
          let id k = s (Printf.sprintf "%s %d %d" db n k) in
          ignore (run ~db [ ("insert", s "c"); ("documents", documents (List.init (1 + (n mod 3)) id)) ]);
          if n mod 7 = 0 then Eio.Time.sleep clock 0.001
        done
      in
      let ids = ref [] and seen = ref (last ()) in
      let all = 3 * List.fold_left ( + ) 0 (List.init rounds (fun n -> 1 + ((n + 1) mod 3))) in
      let hear entry =
        check "in the order of time" (time entry > time (d [ ("ts", !seen) ]));
        seen := get "ts" entry;
        let of_one e = if get "op" e = s "i" then ids := get "o._id" e :: !ids in
        match get "o.applyOps" entry with Array several -> List.iter of_one several | _ -> of_one entry
      in
      let rec follow round =
        let answer = run ~db:"local" (query [ ("ts", d [ ("$gt", !seen) ]); ("op", d [ ("$ne", s "n") ]) ] ~more:[ ("tailable", yes); ("awaitData", yes); ("batchSize", i (round mod 5)) ]) in
        List.iter hear (batch answer);
        for _ = 1 to 3 do
          if List.length !ids < all then
            List.iter hear (batch (run ~db:"local" [ ("getMore", cursor answer); ("collection", s "oplog.rs"); ("batchSize", i 4); ("maxTimeMS", i 100) ]))
        done;
        ignore (run ~db:"local" [ ("killCursors", s "oplog.rs"); ("cursors", l [ cursor answer ]) ]);
        if List.length !ids < all then follow (round + 1)
      in
      Eio.Fiber.all ((fun () -> follow 0) :: List.map write [ "a"; "b"; "x" ]);
      check_eq "each" ~show:string_of_int ~expected:all ~got:(List.length !ids);
      check_eq "once" ~show:string_of_int ~expected:all ~got:(List.length (List.sort_uniq Bson.compare !ids)))

let%test_unit "it is the same from either end, and no entry is too large" =
  with_set (fun _ run ->
      ignore (run [ ("insert", s "small"); ("documents", documents (List.init 350 i)) ]);
      let large = Bson.str (String.make (1024 * 1024) 'x') in
      ignore (run ~db:"u" [ ("insert", s "large"); ("documents", l (List.init 20 (fun n -> d [ ("_id", i n); ("large", large) ]))) ]);
      ignore (run ~db:"u" [ ("dropDatabase", i 1) ]);
      let x = session () and many first_id n = documents (List.init n (fun k -> i (first_id + k))) in
      let statement n (db, count) = ignore (run ~db ([ ("insert", s "small"); ("documents", many 1000 count) ] @ (if n = 0 then first else next) x 1)) in
      List.iter (fun db -> ignore (run ~db [ ("create", s "small") ])) [ "a"; "b"; "z" ];
      List.iteri statement [ ("t", 130); ("z", 50); ("a", 230); ("b", 3) ];
      ignore (run ~db:"admin" (commit @ next x 1));
      let all more =
        let rec rest answer = batch answer @ match cursor answer with Int64 0L -> [] | id -> rest (run ~db:"local" [ ("getMore", id); ("collection", s "oplog.rs") ]) in
        rest (run ~db:"local" (query [] ~more))
      in
      let forwards = all [] in
      let shown = List.map (fun e -> Digest.to_hex (Digest.string (Codec.encode e))) in
      check_eq "backwards" ~show:(String.concat " ") ~expected:(shown forwards) ~got:(List.rev (shown (all [ ("sort", d [ ("$natural", i (-1)) ]) ])));
      check "each has its own time" (List.sort_uniq Int.compare (List.map time forwards) = List.map time forwards);
      check "small enough" (List.for_all (fun e -> String.length (Codec.encode e) < 16_800_000) forwards);
      let number e = match get "o.applyOps" e with Array several -> List.length several | _ -> 1 in
      check_eq "all of it" ~show:string_of_int ~expected:(1 + 350 + 1 + 20 + 2 + 3 + 413) ~got:(List.fold_left (fun n e -> n + number e) 0 forwards);
      let of_x = List.filter (fun e -> get "txnNumber" e = Int64 1L) forwards in
      let show l = String.concat " " (List.map string_of_int l) in
      check_eq "a transaction in parts" ~show ~expected:[ 100; 100; 100; 100; 13 ] ~got:(List.map number of_x);
      let numbered selector = get "cursor.firstBatch.0.n" (run ~db:"local" [ ("aggregate", s "oplog.rs"); ("pipeline", l [ d [ ("$match", d selector) ]; d [ ("$count", s "n") ] ]); ("cursor", d []) ]) in
      check "a pipeline reads it, too" (Bson.equal (numbered [ ("ts", d [ ("$gte", get "ts" (List.nth forwards 2)) ]) ]) (i (List.length forwards - 2))))

let%test_unit "it goes back as far as the logs of all databases" =
  with_server (fun server ->
      let small = Databases.get server.databases "small" and busy = Databases.get server.databases "busy" in
      Engine.keep_log small (Some Burrow.Oplog.usual);
      Engine.keep_log busy (Some { Burrow.Oplog.usual with bytes = 100_000 });
      let write engine n = ignore (Engine.insert engine (Engine.collection engine "c") (d [ ("_id", i n); ("text", s (String.make 1000 'x')) ])) in
      write small 1;
      for n = 1 to 1000 do write busy n done;
      write small 2;
      let entries backwards =
        let log = Oplog_reader.open_ server.databases ~since:Burrow.Clock.none ~backwards in
        List.of_seq (Seq.of_dispenser (fun () -> Oplog_reader.next log))
      in
      let of_ ns entries = List.filter (fun e -> get "ns" e = s ns) entries in
      let forwards = entries false in
      let kept = Engine.oplog_last busy in
      check_eq "all that the busy one has" ~show:string_of_int ~expected:(kept.lsn - Engine.oplog_first busy + 1) ~got:(List.length (of_ "busy.c" forwards));
      check "which is not all" (Engine.oplog_first busy > 1);
      check_eq "and what was written to the other since then" ~show:string_of_int ~expected:1 ~got:(List.length (of_ "small.c" forwards));
      check "from the other end, too" (List.equal Bson.equal forwards (List.rev (entries true))))

let%test_unit "nobody writes it, and it is there when the set has begun" =
  let names (run : ?db:string -> _) = List.map (fun c -> Bson.to_string (get "name" c)) (batch (run ~db:"local" [ ("listCollections", i 1) ])) in
  with_set (fun _ run ->
      let on_it name more = run ~db:"local" ((name, s "oplog.rs") :: more) in
      check "it is told of" (List.mem {|"oplog.rs"|} (names run));
      refused 73 (fun () -> on_it "insert" [ ("documents", documents [ i 1 ]) ]);
      refused 73 (fun () -> on_it "delete" [ ("deletes", l [ d [ ("q", d []); ("limit", i 0) ] ]) ]);
      refused 5255000 (fun () -> on_it "drop" []);
      refused 2 (fun () -> run ~db:"local" (query [] ~more:(("tailable", yes) :: newest)));
      is "its size is said" "capped" yes (on_it "collStats" []));
  with_server ~replica_set:(Burrow_server.replica_set ~begun:false "rs") (fun server ->
      let run ?(db = "t") command = Client.run (server.connect ()) ~db command in
      check "not before" (names run = []);
      ignore (run ~db:"admin" [ ("replSetInitiate", d []) ]);
      check "but then" (List.mem {|"oplog.rs"|} (names run));
      is "and it begins with that" "cursor.firstBatch.0.o.msg" (s "initiating set") (run ~db:"local" (query [])))

(* ---- done again ------------------------------------------------------------------------------------------ *)

let%test_unit "another server can do all of it again, also what it has already" =
  let entries =
    with_set (fun _ run ->
        let update id u = ignore (run [ ("update", s "c"); ("updates", l [ d [ ("q", d [ ("_id", i id) ]); ("u", d u) ] ]) ]) in
        ignore (run [ ("insert", s "c"); ("documents", documents (List.init 5 i)) ]);
        update 1 [ ("$set", d [ ("a", d [ ("b", l [ i 1; i 2; i 3 ]) ]); ("n", i 1) ]) ];
        update 1 [ ("$push", d [ ("a.b", i 4) ]); ("$unset", d [ ("n", i 1) ]) ];
        update 1 [ ("$set", d [ ("a", i 5) ]) ];
        update 2 [ ("whole", yes) ];
        ignore (run [ ("delete", s "c"); ("deletes", l [ d [ ("q", d [ ("_id", i 3) ]); ("limit", i 1) ] ]) ]);
        ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []) ]);
        ignore (run [ ("insert", s "gone"); ("documents", documents [ i 1 ]) ]);
        ignore (run [ ("drop", s "gone") ]);
        ignore (run [ ("insert", s "old"); ("documents", documents [ i 1 ]) ]);
        ignore (run ~db:"admin" [ ("renameCollection", s "t.old"); ("to", s "t.new") ]);
        ignore (run [ ("collMod", s "new"); ("validator", d [ ("a", i 1) ]) ]);
        ignore (run [ ("aggregate", s "new"); ("pipeline", l [ d [ ("$set", d [ ("out", yes) ]) ]; d [ ("$out", s "gone") ] ]); ("cursor", d []) ]);
        ignore (run [ ("convertToCapped", s "gone"); ("size", i 4096) ]);
        let empty = d [ ("_id", i 2); ("at", Timestamp { t = 0; i = 0 }) ] in
        ignore (run [ ("insert", s "new"); ("documents", l [ empty ]); ("bypassDocumentValidation", yes); ("bypassEmptyTsReplacement", yes) ]);
        batch (run ~db:"local" (query [])))
  in
  with_server (fun server ->
      let run ?(db = "t") command = Client.run (server.connect ()) ~db command in
      let apply entries = Client.ask (server.connect ()) ~db:"admin" [ ("applyOps", l entries) ] in
      let ends_with code results entries =
        let answer = apply entries in
        is "it is refused" "code" (i code) answer;
        is "so far it got" "results" (l results) answer
      in
      let all () =
        let documents name = batch (run [ ("find", s name); ("sort", d [ ("_id", i 1) ]) ]) in
        let named c = d [ ("name", get "name" c); ("validator", get "options.validator" c); ("size", get "options.size" c) ] in
        l (List.map named (batch (run [ ("listCollections", i 1) ])) @ documents "v" @ documents "new" @ documents "gone")
      in
      List.iter (fun entry -> is (Bson.to_string entry) "errmsg" Null (apply [ entry ])) entries;
      let once = all () in
      let named ?(size = Bson.Null) name validator = d [ ("name", s name); ("validator", validator); ("size", size) ] and one id more = d (("_id", i id) :: more) in
      check_eq "it is all there" ~show:Bson.to_string ~equal:Bson.same
        ~expected:(l [ named "c" Null; named "gone" Null ~size:(i 4096); named "new" (d [ ("a", i 1) ]); named "system.views" Null; named "v" Null;
                       one 0 []; one 1 [ ("a", i 5) ]; one 2 [ ("whole", yes) ]; one 4 []; one 1 []; one 2 [ ("at", Timestamp { t = 0; i = 0 }) ];
                       one 1 [ ("out", yes) ] ])
        ~got:once;
      (* a document that is newer than an entry: its array is a number by now *)
      let changes_an_array e = get "o.diff.sa" e <> Null in
      check "there is one" (List.exists changes_an_array entries);
      is "that is no mistake" "results" (l [ yes ]) (apply (List.filter changes_an_array entries));
      check_eq "and nothing is another" ~show:Bson.to_string ~equal:Bson.same ~expected:once ~got:(all ());
      let insert ?(ns = "t.c") id = d [ ("op", s "i"); ("ns", s ns); ("o", d [ ("_id", id) ]) ] in
      ends_with 26 [ yes; no ] [ insert (i 7); insert ~ns:"t.none" (i 1); insert (i 8) ];
      check_eq "what comes after a refusal is not done" ~show:string_of_int ~expected:1 ~got:(List.length (batch (run [ ("find", s "c"); ("filter", d [ ("_id", d [ ("$gt", i 4) ]) ]) ])));
      ends_with 8 [ no; yes ] [ d [ ("op", s "u"); ("ns", s "t.c"); ("o", d [ ("$v", i 2); ("diff", d []) ]); ("o2", one 99 []) ]; insert (i 9) ];
      let any = d [ ("$gt", i 0) ] and before = all () in
      is "an _id that looks like a condition is none" "results" (l [ yes ]) (apply [ d [ ("op", s "d"); ("ns", s "t.c"); ("o", d [ ("_id", any) ]) ] ]);
      check_eq "and removes nothing" ~show:Bson.to_string ~equal:Bson.same ~expected:before ~got:(all ());
      ends_with 115 [ no ] [ d [ ("op", s "c"); ("ns", s "t.$cmd"); ("o", d [ ("createIndexes", s "c") ]) ] ];
      ends_with 2 [ no ] [ d [ ("op", s "x"); ("ns", s "t.c"); ("o", d []) ] ])

let%test_unit "who asks for it has to be allowed each part of it, before the first is done" =
  with_server ~users:[ Burrow_server.user "ann" ~password:"x" ~roles:[ Role.read_write "t" ] ] (fun server ->
      let run ~db command = Client.run (server.connect ~login:("ann", "x") ()) ~db command in
      ignore (run ~db:"t" [ ("create", s "c") ]);
      let insert ns = d [ ("op", s "i"); ("ns", s ns); ("o", d [ ("_id", i 1) ]) ] in
      let several entries = d [ ("op", s "c"); ("ns", s "admin.$cmd"); ("o", d [ ("applyOps", l entries) ]) ] in
      refused 13 (fun () -> run ~db:"admin" [ ("applyOps", l [ insert "t.c"; several [ insert "other.c" ] ]) ]);
      refused 13 (fun () -> run ~db:"admin" [ ("applyOps", l [ d [ ("op", s "c"); ("ns", s "t.$cmd"); ("o", d [ ("dropDatabase", i 1) ]) ] ]) ]);
      check "nothing was done" (batch (run ~db:"t" [ ("find", s "c") ]) = []);
      is "what is allowed" "applied" (i 1) (run ~db:"admin" [ ("applyOps", l [ several [ insert "t.c" ] ]) ]))
