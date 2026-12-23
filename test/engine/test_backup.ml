(* A copy of a database that is in use, and going forward from it. *)
open Support

let doc n more = d (("_id", i n) :: more)

let%test_unit "a copy while others write, taken forward to a moment" =
  List.iter
    (fun compact ->
      with_docs (List.init 500 (fun n -> doc n [ ("n", i n) ])) (fun db c ->
          index db c [ ("n", up) ];
          let copy = directory () and last = ref 499 in
          Eio.Fiber.first
            (fun () -> Engine.backup db ~compact copy)
            (fun () -> while true do incr last; ignore (Engine.insert db c (doc !last [ ("n", i !last) ])) done);
          for n = !last + 1 to !last + 10 do ignore (Engine.insert db c (doc n [ ("n", i n) ])) done;
          let target = Engine.oplog_lsn db and there = Engine.count db c all in
          ignore (Engine.remove db c all);
          Eio.Switch.run (fun sw ->
              using ~sw ~dir:copy (fun old ->
                  let k = Engine.collection old "t" in
                  let n = Engine.count old k all in
                  check "the state of one moment" (n >= 500 && n <= there);
                  check "with its index" (Engine.count old k (d [ ("n", d [ ("$gte", i 0) ]) ]) = n);
                  let missed = Engine.oplog_tail db ~from_lsn:(Engine.oplog_lsn old) ~limit:max_int in
                  Engine.oplog_apply old (List.filter (fun (e : Oplog.entry) -> e.lsn <= target) missed);
                  check_eq "before the mistake" ~show:string_of_int ~expected:there ~got:(Engine.count old k all)))))
    [ true; false ]

let%test_unit "how much there is" =
  with_docs (List.init 100 (fun n -> doc n [ ("x", s (String.make 1000 'x')) ])) (fun db c ->
      let { Store.used_bytes; free_bytes; map_bytes; disk_bytes; disk_free_bytes } = Engine.usage db in
      check "between the documents and the map" (used_bytes > 100_000L && used_bytes < map_bytes);
      check "on a disk" (used_bytes < disk_bytes && disk_free_bytes < disk_bytes);
      ignore (Engine.remove db c all);
      check "what is removed gives room for more" (Int64.sub (Engine.usage db).free_bytes free_bytes > 80_000L);
      Engine.sync db)

let () = exit (run ())
