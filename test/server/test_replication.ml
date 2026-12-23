open Support
module Engine = Burrow.Engine
module Replica = Burrow.Replica

let%test_unit "a replica of a database elsewhere" =
  with_server ~users:[ Burrow_server.user "replica" ~password:"x" ~roles:[ Role.read "shop" ] ] (fun server ->
      let source = Burrow.Databases.get server.databases "shop" in
      let c = Engine.collection source "c" in
      let client = server.connect ~login:("replica", "x") () in
      Eio.Switch.run (fun sw ->
          let copy = Engine.open_ ~sw ~durability:No_sync (directory ()) in
          let replica = Replica.create copy in
          let rec follow () = if Replica.step replica ~pull:(Replication.pull client ~db:"shop" ~limit:7 |> fun pull ~from_lsn -> pull ~from_lsn ()) > 0 then follow () in
          let same what =
            follow ();
            let all e = Engine.find e (Engine.collection e "c") (d []) in
            check_eq what ~show:string_of_int ~expected:(List.length (all source)) ~got:(List.length (all copy));
            check "document by document" (List.for_all2 Bson.same (all source) (all copy));
            let range = Replication.range client ~db:"shop" in
            check "with nothing missing" (Replica.lag replica ~source_lsn:range.last = 0L && not (Replica.too_stale replica ~source_floor:range.floor))
          in
          for n = 1 to 30 do ignore (Engine.insert source c (d [ ("_id", i n); ("n", i n) ])) done;
          same "inserted";
          ignore (Engine.update source c ~multi:true ~upsert:false (d [ ("n", d [ ("$gt", i 20) ]) ]) (d [ ("$inc", d [ ("n", i 1) ]) ]));
          ignore (Engine.remove source c (d [ ("n", d [ ("$lt", i 5) ]) ]));
          Engine.ensure_index source c ~name:"n" ~keys:(d [ ("n", i 1) ]) ~unique:true ~sparse:false;
          same "changed";
          check_eq "indexes, too" ~show:(String.concat " ") ~expected:[ "n" ] ~got:(Engine.index_names (Engine.collection copy "c"));
          refused 13 (fun () -> Replication.pull client ~db:"other" ~from_lsn:0L ())))

let () = exit (run ())
