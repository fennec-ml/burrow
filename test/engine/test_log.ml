(* The log, and what follows it: a replica, and a backup taken forward. *)
open Support

let doc n more = d (("_id", i n) :: more)
let tail ?(from_lsn = 0L) ?(limit = max_int) db = Engine.oplog_tail db ~from_lsn ~limit
let lsn what expected got = check_eq what ~show:Int64.to_string ~expected ~got

let show (e : Oplog.entry) =
  let what =
    match (e.op, e.what) with
    | Command, Document doc -> fst (List.hd (Bson.fields (Codec.decode doc)))
    | _, Document doc -> Bson.to_string (Codec.decode doc)
    | _, Changed delta -> Bson.to_string (Query.Delta.describe delta)
    | _, Nothing -> "nothing"
  in
  Printf.sprintf "%Ld %s %s" e.lsn e.ns what

let entries what expected got = check_eq what ~show:(String.concat "\n") ~expected ~got:(List.map show got)

let%test_unit "what is in it" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (doc 1 []));
      ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false all (d [ ("m", i 1) ]));
      ignore (Engine.remove db c all);
      index db c [ ("n", up) ];
      (try ignore (Engine.insert db c (d [ ("_id", l []) ])) with Refused.Refused _ -> ());
      entries "the writes that changed something"
        [ "1 t create"; "2 t {_id: 1}"; "3 t {updatedFields: {n: 1}, removedFields: [], truncatedArrays: []}"; "4 t {_id: 1, m: 1}"; "5 t nothing"; "6 t createIndex" ]
        (tail db);
      check "to bytes and back" (List.map (fun e -> Oplog.decode (Oplog.encode e)) (tail db) = tail db);
      check "from the fourth on" (List.length (tail ~from_lsn:3L db) = 3 && List.length (tail ~limit:1 db) = 1))

let%test_unit "it keeps as many as it should" =
  let dir = directory () in
  with_db ~dir ~oplog_keep:10 (fun db ->
      let c = Engine.collection db "t" in
      for n = 1 to 50 do ignore (Engine.insert db c (doc n [])) done;
      lsn "newest" 51L (Engine.oplog_lsn db);
      lsn "oldest" 42L (Engine.oplog_floor db));
  with_db ~dir (fun db ->
      ignore (Engine.insert db (Engine.collection db "t") (doc 51 []));
      lsn "it goes on where it was" 52L (Engine.oplog_lsn db));
  with_db ~oplog_keep:0 (fun db ->
      ignore (Engine.insert db (Engine.collection db "t") (doc 1 []));
      lsn "or there is none" 0L (Engine.oplog_lsn db))

let%test_unit "reading it from a place" =
  with_db ~oplog_keep:20 (fun db ->
      let c = Engine.collection db "t" and u = Engine.collection db "u" in
      let read ?ns ?bytes ~after most = match Engine.oplog_read db ~after ?ns ?bytes most with Some found -> found | None -> fail "it was all there" in
      let seen = List.init 5 (fun n -> ignore (Engine.insert db c (doc n [])); ignore (Engine.insert db u (doc n [])); Engine.oplog_last db) in
      let third = List.nth seen 2 and last = List.nth seen 4 in
      entries "of one collection, and what happens to collections" [ "1 t create"; "2 t {_id: 0}"; "3 u create"; "5 t {_id: 1}" ]
        (fst (read ~ns:"t" ~after:Oplog.start 6));
      check "and how far that was" (snd (read ~ns:"t" ~after:Oplog.start 100) = last);
      check "a few bytes are one entry" (List.length (fst (read ~bytes:1 ~after:Oplog.start 100)) = 1);
      check "nothing behind the last" (read ~after:last 100 = ([], last));
      check "every place has its time" (List.for_all (fun (place : Oplog.place) -> Engine.oplog_at db place.time = Some place) seen);
      check "before all of them, and after" (Engine.oplog_at db (0, 0) = Some Oplog.start && Engine.oplog_at db (max_int, 0) = Some last);
      for n = 6 to 30 do ignore (Engine.insert db c (doc n [])) done;
      check "what was trimmed is missed" (Engine.oplog_read db ~after:third 1 = None && Engine.oplog_at db third.time = None && Engine.oplog_at db (0, 0) = None))

let%test_unit "times go on, whatever the clock says" =
  let before = Clock.now () in
  let a = Clock.next ~after:(0, 0) in
  let ahead = (fst a + 1000, 0xFFFFFFFE) in
  check "each is greater" (a > before && Clock.next ~after:(0, 0) > a && Clock.next ~after:ahead = (fst ahead, 0xFFFFFFFF));
  check "also at the end of a second" (Clock.next ~after:(0, 0) = (fst ahead + 1, 1) && Clock.now () = (fst ahead + 1, 1))

let%test_unit "who waits hears of what is written" =
  with_db (fun db ->
      let c = Engine.collection db "t" and heard = ref 0 in
      Eio.Fiber.all
        (List.init 3 (fun _ () -> Engine.oplog_await db ~after:0L; Engine.oplog_await db ~after:3L; incr heard)
        @ [ (fun () -> for n = 1 to 3 do Eio_unix.sleep 0.01; check "not before" (!heard = 0); ignore (Engine.insert db c (doc n [])) done) ]);
      check "all of them" (!heard = 3))

let same what a b =
  let contents db =
    List.map
      (fun name -> let c = Engine.collection db name in (name, Engine.find db c ~sort:(d [ ("_id", up) ]) all, Engine.index_names c, Option.map Validation.options (Engine.validation c)))
      (Engine.collection_names db)
  in
  let show l = String.concat "\n" (List.map (fun (n, docs, ix, _) -> Printf.sprintf "%s [%s]\n%s" n (String.concat "," ix) (show_docs docs)) l) in
  check_eq what ~show ~expected:(contents a) ~got:(contents b)

let some_of_everything db =
  let c = Engine.collection db "t" and u = Engine.collection db "u" in
  for n = 1 to 40 do ignore (Engine.insert db c (doc n [ ("n", i (n mod 5)); ("tags", l [ i n; i 0 ]) ])) done;
  index db c [ ("n", up) ];
  index ~unique:true db c [ ("tags", up); ("_id", up) ];
  ignore (Engine.update db c ~multi:true ~upsert:false (d [ ("n", i 3) ]) (set [ ("n", i 9) ]));
  ignore (Engine.remove db c (d [ ("n", i 1) ]));
  (try index db c [ ("n", up); ("x", up) ]; index ~unique:true db c [ ("n", down) ] with Refused.Refused (11000, _) -> ());
  Engine.modify db c (d [ ("index", d [ ("name", s "n_1"); ("expireAfterSeconds", Float 1e6); ("hidden", Bson.bool true) ]) ]);
  Engine.set_validation db u (Validation.make ~level:Moderate (d [ ("a", i 1) ]));
  ignore (Engine.insert db u (doc 1 [ ("a", i 1) ]));
  Engine.drop_collection db "gone";
  ignore (Engine.insert db (Engine.collection db "gone") (doc 1 []));
  Engine.drop_collection db "gone";
  Engine.drop_index db c ~name:"n_1"

let%test_unit "a replica that follows from the beginning" =
  let dir = directory () in
  with_db (fun source ->
      some_of_everything source;
      let pull ~from_lsn = tail source ~from_lsn ~limit:7 in
      Eio.Switch.run (fun sw ->
          using ~sw ~dir (fun copy ->
              let r = Replica.create copy in
              ignore (Replica.step r ~pull);
              ignore (Replica.step r ~pull);
              lsn "some of the way" 14L (Replica.last_applied r));
          (* and goes on after a restart *)
          using ~sw ~dir (fun copy ->
              let r = Replica.create copy in
              while Replica.step r ~pull > 0 do () done;
              lsn "no lag" 0L (Replica.lag r ~source_lsn:(Engine.oplog_lsn source));
              same "the same contents" source copy;
              check "the same log, for a replica of the replica" (tail copy = tail source);
              Engine.oplog_apply copy (tail source);
              same "applying it all again changes nothing" source copy;
              check "not stale" (not (Replica.too_stale r ~source_floor:(Engine.oplog_floor source)));
              check "stale" (Replica.too_stale r ~source_floor:(Int64.add 2L (Engine.oplog_lsn source))))))

let%test_unit "observers of a replica hear of it" =
  with_db (fun source ->
      Eio.Switch.run (fun sw ->
          using ~sw (fun copy ->
              let heard = ref [] in
              let c = Engine.collection copy "t" in
              let hear e = heard := e :: !heard in
              ignore (Engine.observe copy c (Backend.query ()) (Observer.by_fields ~added:(fun id _ -> hear ("+" ^ id)) ~changed:(fun id _ _ -> hear ("~" ^ id)) ~removed:(fun id -> hear ("-" ^ id))) : unit -> unit);
              let s = Engine.collection source "t" in
              ignore (Engine.insert source s (doc 1 []));
              ignore (Engine.update source s ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
              ignore (Engine.remove source s all);
              let r = Replica.create copy in
              while Replica.step r ~pull:(fun ~from_lsn -> tail source ~from_lsn ~limit:1) > 0 do () done;
              check_eq "all of it, one by one" ~show:(String.concat " ") ~expected:[ "+1"; "~1"; "-1" ] ~got:(List.rev !heard))))

let () = exit (run ())
