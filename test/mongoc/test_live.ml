(* What the contract does not say of live queries, because it is about the one change stream behind them. *)

let watch ?(selector = d []) c =
  let seen = Hashtbl.create 16 and told = ref 0 in
  let h =
    Burrow_db.observe_changes c (Backend.query ~selector ())
      ~added:(fun id doc -> incr told; Hashtbl.replace seen id doc)
      ~changed:(fun id fields cleared ->
        incr told;
        Hashtbl.replace seen id (Query.Diff.merge_doc (Hashtbl.find seen id) ~updated:(Bson.fields fields) ~removed:cleared))
      ~removed:(fun id -> incr told; Hashtbl.remove seen id)
  in
  (h, seen, told)

let add c n = ignore (Burrow_db.insert c (d [ ("n", i n) ]))

let sees what seen n =
  settle (fun () -> Hashtbl.length seen = n);
  check_eq what ~expected:n ~got:(Hashtbl.length seen)

let connections t = match Bson.get (t.admin [ ("serverStatus", i 1) ]) "connections" with Some c -> Option.get (Bson.get_int c "current") | None -> 0

let%test_unit "many collections share one stream [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let all = List.init 20 (fun n -> Burrow_db.collection t.db (Printf.sprintf "c%d" n)) in
      let begin_ c = add c 0; let _, seen, _ = watch c in (c, seen) in
      let first = begin_ (List.hd all) in
      let before = connections t in
      (* what is written may reach the stream at the very moment when it is to get one collection more *)
      let watched = first :: List.map begin_ (List.tl all) in
      List.iter (fun (c, _) -> add c 1) watched;
      List.iter (fun (_, seen) -> sees "both" seen 2) watched;
      check "with a few connections" (connections t < before + 5))

let%test_unit "a document is never told of as it was before [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" and one = d [ ("_id", s "a") ] in
      (* the stream is there, and what is written now is still to come when the next one observes *)
      let first, _, _ = watch c in
      for round = 1 to 20 do
        ignore (Burrow_db.update c ~multi:false ~upsert:true one (set [ ("n", i 0) ]));
        for n = 1 to 5 do ignore (Burrow_db.update c ~multi:false ~upsert:true one (set [ ("n", i ((round * 10) + n)) ])) done;
        let h, seen, told = watch c in
        check_eq "as it is" ~expected:(Some ((round * 10) + 5)) ~got:(Bson.get_int (Hashtbl.find seen "a") "n");
        let opened = ref false in
        Burrow_db.fence c (fun () -> opened := true);
        settle (fun () -> !opened);
        check_eq "told once" ~expected:1 ~got:!told;
        h.stop ()
      done;
      first.stop ())

let%test_unit "a fence waits for what this program wrote, and for nothing else [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" in
      let at_once () = let opened = ref false in Burrow_db.fence c (fun () -> opened := true); !opened in
      check "nobody observes" (at_once ());
      let h, seen, _ = watch c in
      add c 1;
      let there = ref (-1) in
      Burrow_db.fence c (fun () -> there := Hashtbl.length seen);
      settle (fun () -> !there >= 0);
      check_eq "after the change" ~expected:1 ~got:!there;
      check "nothing new" (at_once ());
      ignore (Burrow_db.update c ~multi:true ~upsert:false (d [ ("n", i 77) ]) (set [ ("x", i 1) ]));
      check "nothing was changed" (at_once ());
      Burrow_db.transaction (fun () -> add c 2);
      let there = ref (-1) in
      Burrow_db.fence c (fun () -> there := Hashtbl.length seen);
      settle (fun () -> !there >= 0);
      check_eq "after a transaction" ~expected:2 ~got:!there;
      h.stop ())

let cut_off t =
  let mine = d [ ("$currentOp", d [ ("allUsers", Bson.bool true); ("idleCursors", Bson.bool true) ]) ] in
  let ops = t.admin [ ("aggregate", i 1); ("pipeline", Bson.array [ mine ]); ("cursor", d []) ] in
  let killed = ref 0 in
  List.iter
    (fun op ->
      match (Bson.get_string op "ns", Bson.get op "opid", Bson.get_string op "op") with
      | Some ns, Some id, Some "getmore" when String.starts_with ~prefix:(t.name ^ ".") ns -> incr killed; ignore (t.admin [ ("killOp", i 1); ("op", id) ])
      | _ -> ())
    (match Bson.get ops "cursor" with Some c -> Option.get (Bson.get_list c "firstBatch") | None -> []);
  !killed

let%test_unit "a stream that breaks is opened again, and nothing is missed [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" in
      let h, seen, _ = watch c in
      add c 1;
      sees "before" seen 1;
      settle (fun () -> cut_off t > 0);
      add c 2;
      sees "after" seen 2;
      h.stop ())

let%test_unit "a collection that is dropped, and a database [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let c = Burrow_db.collection t.db "c" and other = Burrow_db.collection t.db "other" in
      let run = Client.run (Client.connect ~sw:t.sw t.uri) ~db:t.name in
      let a, seen, _ = watch c and b, others, _ = watch other in
      add c 1; add c 2; add other 1;
      sees "there" seen 2; sees "there" others 1;
      ignore (run [ ("drop", s "c") ]);
      sees "dropped" seen 0;
      check_eq "the other one stays" ~expected:1 ~got:(Hashtbl.length others);
      add c 3;
      sees "made again" seen 1;
      ignore (run [ ("dropDatabase", i 1) ]);
      sees "all dropped" seen 0; sees "all dropped" others 0;
      add other 2;
      sees "and again" others 1;
      a.stop (); b.stop ())

let%test_unit "a collection that takes the place of another [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let c = Burrow_db.collection t.db "c" and next = Burrow_db.collection t.db "next" in
      let h, seen, _ = watch c in
      add c 1;
      sees "there" seen 1;
      List.iter (add next) [ 1; 2; 3 ];
      ignore (t.admin [ ("renameCollection", s (t.name ^ ".next")); ("to", s (t.name ^ ".c")); ("dropTarget", Bson.bool true) ]);
      sees "the documents of the other one" seen 3;
      add c 4;
      sees "and what comes to them" seen 4;
      h.stop ())

(* The documents of a transaction are one point in time, and these are more than the 16 MB of one answer. *)
let%test_unit "a fence waits for all of a large transaction [budget 30s: it starts a mongod]" =
  on_server (fun t ->
      let c = Burrow_db.collection t.db "c" in
      let h, seen, _ = watch c in
      let long = String.make 6_000 'x' in
      Burrow_db.transaction (fun () -> ignore (Burrow_db.insert_many c (List.init 3000 (fun n -> d [ ("n", i n); ("long", s long) ]))));
      let there = ref (-1) in
      Burrow_db.fence c (fun () -> there := Hashtbl.length seen);
      settle (fun () -> !there >= 0);
      check_eq "all of them" ~expected:3000 ~got:!there;
      h.stop ())

let%test_unit "from several domains at once [budget 30s: it starts a mongod]" =
  on_both (fun t ->
      let domains = Eio.Stdenv.domain_mgr t.env in
      Eio.Fiber.List.iter
        (fun n ->
          Eio.Domain_manager.run domains (fun () ->
              let c = Burrow_db.collection t.db (Printf.sprintf "c%d" (n mod 3)) in
              let h, seen, _ = watch ~selector:(d [ ("n", i n) ]) c in
              for _ = 1 to 20 do add c n done;
              sees "its own" seen 20;
              h.stop ()))
        [ 0; 1; 2; 3; 4; 5 ])

let () = exit (run ())
