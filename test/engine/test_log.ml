(* The log, and what follows it: a replica, and a backup taken forward. *)
open Support

let doc n more = d (("_id", i n) :: more)
let tail ?(from_lsn = 0L) ?(limit = max_int) db = Engine.oplog_tail db ~from_lsn ~limit
let lsn what expected got = check_eq what ~show:Int64.to_string ~expected ~got

let%test_unit "what is in it" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (doc 1 []));
      ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
      ignore (Engine.remove db c all);
      index db c [ ("n", up) ];
      (try ignore (Engine.insert db c (d [ ("_id", l []) ])) with Refused.Refused _ -> ());
      let entries = tail db in
      check "the writes that changed something"
        (List.map (fun (e : Oplog.entry) -> (e.lsn, e.op, e.ns, e.doc)) entries
         |> List.map (function lsn, Oplog.Command, ns, Some x -> (lsn, Oplog.Command, ns, Some (d [ (fst (List.hd (Bson.fields x)), Null) ])) | e -> e)
         = [ (1L, Insert, "t", Some (doc 1 [])); (2L, Update, "t", Some (doc 1 [ ("n", i 1) ])); (3L, Delete, "t", None); (4L, Command, "t", Some (d [ ("createIndex", Null) ])) ]);
      check "to BSON and back" (List.map (fun e -> Oplog.entry_of_bson (Oplog.bson_of_entry e)) entries = entries);
      check "from the third on" (List.length (tail ~from_lsn:2L db) = 2 && List.length (tail ~limit:1 db) = 1))

let%test_unit "it keeps as many as it should" =
  let dir = directory () in
  with_db ~dir ~oplog_keep:10 (fun db ->
      let c = Engine.collection db "t" in
      for n = 1 to 50 do ignore (Engine.insert db c (doc n [])) done;
      lsn "newest" 50L (Engine.oplog_lsn db);
      lsn "oldest" 41L (Engine.oplog_floor db));
  with_db ~dir (fun db ->
      ignore (Engine.insert db (Engine.collection db "t") (doc 51 []));
      lsn "it goes on where it was" 51L (Engine.oplog_lsn db));
  with_db ~oplog_keep:0 (fun db ->
      ignore (Engine.insert db (Engine.collection db "t") (doc 1 []));
      lsn "or there is none" 0L (Engine.oplog_lsn db))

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
              check "the same log, for a replica of the replica" (List.map (fun (e : Oplog.entry) -> { e with ts = 0. }) (tail copy) = List.map (fun (e : Oplog.entry) -> { e with ts = 0. }) (tail source));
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
              ignore (Engine.observe_changes copy c (Backend.query ()) ~added:(fun id _ -> hear ("+" ^ id)) ~changed:(fun id _ _ -> hear ("~" ^ id)) ~removed:(fun id -> hear ("-" ^ id)) : unit -> unit);
              let s = Engine.collection source "t" in
              ignore (Engine.insert source s (doc 1 []));
              ignore (Engine.update source s ~multi:false ~upsert:false all (set [ ("n", i 1) ]));
              ignore (Engine.remove source s all);
              ignore (Replica.step (Replica.create copy) ~pull:(fun ~from_lsn -> tail source ~from_lsn));
              check_eq "all of it" ~show:(String.concat " ") ~expected:[ "+1"; "~1"; "-1" ] ~got:(List.rev !heard))))

let () = exit (run ())
