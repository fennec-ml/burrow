(* What observers hear of the engine's writes. What a change means for a query is tested with the collections in memory. *)
open Support

let doc n more = d (("_id", i n) :: more)

let observe ?sort ?limit ?fields ?(selector = all) db c =
  let heard = ref [] in
  let hear fmt = Printf.ksprintf (fun e -> heard := e :: !heard) fmt in
  let stop =
    Engine.observe db c
      (Backend.query ~selector ?sort ?limit ?fields ())
      (Observer.by_fields
         ~added:(fun id f -> hear "+%s %s" id (Bson.to_string f))
         ~changed:(fun id f cleared -> hear "~%s %s -%s" id (Bson.to_string f) (String.concat "," cleared))
         ~removed:(fun id -> hear "-%s" id))
  in
  ((fun () -> let l = List.rev !heard in heard := []; l), stop)

let is what expected got = check_eq what ~show:(String.concat " | ") ~expected ~got

let%test_unit "one query" =
  with_docs [ doc 1 [ ("on", i 1); ("n", i 1) ]; doc 2 [ ("on", i 0) ] ] (fun db c ->
      let update n change = ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i n) ]) change) in
      let heard, stop = observe db c ~selector:(d [ ("on", i 1) ]) ~fields:(d [ ("on", i 0) ]) in
      is "to begin with" [ "+1 {n: 1}" ] (heard ());
      ignore (Engine.insert db c (doc 3 [ ("on", i 1) ]));
      ignore (Engine.insert db c (doc 4 [ ("on", i 0) ]));
      update 1 (set [ ("n", i 2) ]);
      update 1 (d [ ("$unset", d [ ("n", i 1) ]) ]);
      update 2 (set [ ("on", i 1) ]);
      update 3 (set [ ("on", i 0) ]);
      ignore (Engine.remove db c (d [ ("_id", i 2) ]));
      is "each in its turn" [ "+3 {}"; "~1 {n: 2} -"; "~1 {} -n"; "+2 {}"; "-3"; "-2" ] (heard ());
      Engine.drop_collection db "t";
      is "dropped" [ "-1" ] (heard ());
      ignore (Engine.insert db c (doc 5 [ ("on", i 1) ]));
      is "and new" [ "+5 {}" ] (heard ());
      stop ();
      ignore (Engine.insert db c (doc 6 [ ("on", i 1) ]));
      is "no more" [] (heard ()))

let%test_unit "a window" =
  with_docs (List.init 5 (fun n -> doc n [ ("n", i n) ])) (fun db c ->
      index db c [ ("n", up) ];
      let heard, _ = observe db c ~sort:(d [ ("n", down) ]) ~limit:2 in
      is "the last two" [ "+4 {n: 4}"; "+3 {n: 3}" ] (heard ());
      ignore (Engine.insert db c (doc 9 [ ("n", i 9) ]));
      is "one pushes out another" [ "-3"; "+9 {n: 9}" ] (heard ());
      ignore (Engine.remove db c (d [ ("n", d [ ("$gte", i 4) ]) ]));
      is "and others come up" [ "+2 {n: 2}"; "+3 {n: 3}" ] (List.sort compare (List.filter (fun e -> e.[0] = '+') (heard ()))))

let%test_unit "whoever begins gets one document after the other, and not all of them at once" =
  let docs = 400 in
  with_docs (List.init docs (fun n -> doc n [ ("l", l (List.init 100 (fun k -> d [ ("k", i k); ("t", Bson.str "some text") ]))) ])) (fun db c ->
      let live () = Gc.full_major (); (Gc.stat ()).live_words in
      let all = let before = live () in let all = Engine.find db c (d []) in let words = live () - before in ignore (Sys.opaque_identity all); words in
      let told = ref 0 and most = ref 0 and before = live () in
      let tell _ = incr told; if !told mod 100 = 0 then most := Int.max !most (live () - before) in
      let stop = Engine.observe db c (Backend.query ()) tell in
      check_eq "told of all" ~show:string_of_int ~expected:docs ~got:!told;
      check (Printf.sprintf "%d words at most, where all are %d" !most all) (!most < all / 20);
      stop ())

let%test_unit "they are what a find gives, however large they are" =
  let sizes = List.init 300 Fun.id @ [ 65_000; 600; 300_000; 1; 2_000_000; 70_000 ] in
  with_docs (List.mapi (fun n size -> doc n [ ("size", i size); ("t", Bson.str (String.make size 'x')) ]) sizes) (fun db c ->
      let told query =
        let all = ref [] in
        let stop = Engine.observe db c query (Observer.by_document ~added:(fun doc -> all := doc :: !all) ~changed:(fun _ _ -> ()) ~removed:ignore) in
        stop ();
        List.rev !all
      in
      List.iter
        (fun (what, (query : Backend.query)) ->
          let expected = Engine.find db c ~sort:query.sort ~limit:query.limit ~fields:query.fields query.selector in
          check what (List.equal Bson.same expected (told query)))
        [ ("all", Backend.query ()); ("some", Backend.query ~selector:(d [ ("_id", d [ ("$gt", i 250) ]) ]) ()); ("none", Backend.query ~selector:(d [ ("_id", i (-1)) ]) ());
          ("without a field", Backend.query ~fields:(d [ ("t", i 0) ]) ()); ("with one", Backend.query ~fields:(d [ ("t", i 1) ]) ());
          ("a window", Backend.query ~sort:(d [ ("_id", down) ]) ~limit:9 ()) ])

let%test_unit "a session is heard of when it is committed" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let heard, _ = observe db c in
      let tx = Engine.begin_txn db in
      ignore (Engine.insert db ~tx c (doc 1 []));
      is "not yet" [] (heard ());
      Engine.commit_txn db tx;
      is "now" [ "+1 {}" ] (heard ());
      let tx = Engine.begin_txn db in
      ignore (Engine.remove db ~tx c all);
      Engine.abort_txn db tx;
      is "never" [] (heard ()))

let%test_unit "an observer may write" =
  with_db (fun db ->
      let c = Engine.collection db "t" and log = Engine.collection db "log" in
      let stop =
        Engine.observe db c (Backend.query ())
          (Observer.by_fields ~changed:(fun _ _ _ -> ()) ~removed:ignore ~added:(fun id _ ->
               ignore (Engine.insert db log (d [ ("of", s id) ]));
               if id = "1" then ignore (Engine.insert db c (doc 2 []))))
      in
      ignore (Engine.insert db c (doc 1 []));
      let heard, wait = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve wait);
      Eio.Promise.await heard;
      check "both are logged" (Engine.count db log all = 2);
      stop ())

let%test_unit "one that begins while others write misses nothing and hears nothing twice" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let counts = Array.init 20 (fun _ -> Hashtbl.create 64) in
      let writer f () = for n = 0 to 99 do ignore (Engine.insert db c (doc ((1000 * f) + n) [])) done in
      let observer k () =
        for _ = 0 to k do Eio.Fiber.yield () done;
        let added id _ = Hashtbl.replace counts.(k) id (1 + Option.value ~default:0 (Hashtbl.find_opt counts.(k) id)) in
        ignore (Engine.observe db c (Backend.query ()) (Observer.by_fields ~added ~changed:(fun _ _ _ -> ()) ~removed:ignore) : unit -> unit)
      in
      Eio.Fiber.all (List.init 5 writer @ List.init 20 observer);
      let heard, wait = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve wait);
      Eio.Promise.await heard;
      Array.iter (fun t -> check "each once" (Hashtbl.length t = 500 && Hashtbl.fold (fun _ n ok -> ok && n = 1) t true)) counts)

(* It keeps what it is told, and says at the end what of that did not fit, and whether it has what is there. *)
let careful db c (q : Backend.query) =
  let shown = Hashtbl.create 64 and wrong = ref [] and counted = ref 0 in
  let note what ok id = if not ok then wrong := Printf.sprintf "%s %s" what id :: !wrong in
  let there = Hashtbl.mem shown in
  let added id fields = note "again" (not (there id)) id; Hashtbl.replace shown id fields in
  let changed id _ _ = note "changed, and never told of" (there id) id in
  let removed id = note "gone, and never told of" (there id) id; Hashtbl.remove shown id in
  ignore (Engine.observe db c q (Observer.by_fields ~added ~changed ~removed) : unit -> unit);
  ignore (Engine.observe_count db c q.selector (( := ) counted) : unit -> unit);
  fun what ->
    let expected = List.length (Engine.find db c q.selector) in
    check_eq what ~show:(String.concat ", ") ~expected:[] ~got:(List.rev !wrong);
    check_eq (what ^ ": so many") ~show:string_of_int ~expected ~got:(Hashtbl.length shown);
    check_eq (what ^ ": counted") ~show:string_of_int ~expected ~got:!counted

let%test_unit "one that begins while very much waits for another hears of all that comes after that, and of nothing before" =
  let beside begin_slow =
    with_db (fun db ->
        let c = Engine.collection db "t" in
        let go_on, wait = Eio.Promise.create () in
        let insert n = ignore (Engine.insert db c (doc n [ ("n", i n) ])) in
        let remove lo hi = ignore (Engine.remove db c (d [ ("n", d [ ("$gte", i lo); ("$lt", i hi) ]) ])) in
        let watch () =
          let heard = ref [] in
          let hear change = heard := (match change with Backend.Inserted doc -> "+" ^ String.concat "" (ids [ doc ]) | Removed id -> "-" ^ Bson.to_string id | _ -> "?") :: !heard in
          ignore (Engine.watch db c hear : unit -> unit);
          fun what expected -> is what expected (List.sort compare !heard)
        in
        Eio.Switch.run (fun sw ->
            ignore (begin_slow db c (fun () -> Eio.Promise.await go_on) : unit -> unit);
            Eio.Fiber.fork ~sw (fun () -> insert 0);
            Eio.Fiber.yield ();
            for n = 1 to 1100 do insert n done;
            remove 0 50;
            let first = careful db c (Backend.query ()) in
            remove 50 52; insert 1101;
            let second = careful db c (Backend.query ()) and some = careful db c (Backend.query ~selector:(d [ ("n", d [ ("$gt", i 50) ]) ]) ()) in
            remove 52 53;
            let watched = watch () in
            remove 53 54; insert 1102;
            Eio.Promise.resolve wait ();
            let heard, told = Eio.Promise.create () in
            Engine.fence c (Eio.Promise.resolve told);
            Eio.Promise.await heard;
            first "the first"; second "the second"; some "one with a selector";
            watched "one that watches" [ "+1102"; "-53" ]))
  in
  beside (fun db c wait -> Engine.observe db c (Backend.query ()) (fun _ -> wait ()));
  beside (fun db c wait -> Engine.watch db c (fun _ -> wait ()))

(* ---- whatever happens to whole collections -------------------------------------------------------------------------- *)

let names = [ "a"; "b"; "c" ]
let pick l = List.nth l (Random.int (List.length l))
let count_of docs = List.length docs

(* what queries of all the collections show, made only of what they have heard; [check] compares that with the collections *)
let mirrors db =
  let queries =
    [ Backend.query (); Backend.query ~selector:(d [ ("n", d [ ("$lt", i 5) ]) ]) (); Backend.query ~sort:(d [ ("n", up); ("_id", up) ]) ~limit:7 () ]
  in
  let follow name (q : Backend.query) =
    let c = Engine.collection db name and shown = Hashtbl.create 64 in
    let id doc = Bson.to_string (Option.get (Bson.get doc "_id")) in
    let added doc = check "it was not there" (not (Hashtbl.mem shown (id doc))); Hashtbl.replace shown (id doc) doc in
    let there doc what = check what (Bson.same (Hashtbl.find shown (id doc)) doc) in
    let changed doc was = there was "it was like this"; Hashtbl.replace shown (id doc) doc in
    let removed was = there was "it was there, and like this"; Hashtbl.remove shown (id was) in
    ignore (Engine.observe db c q (Observer.by_document ~added ~changed ~removed) : unit -> unit);
    fun step ->
      let sorted = List.sort (fun x y -> compare (id x) (id y)) in
      let expected = Engine.find db c ~sort:q.sort ~limit:q.limit q.selector in
      check_docs (Printf.sprintf "%s after %s" name step) (sorted expected) (sorted (List.of_seq (Hashtbl.to_seq_values shown)))
  in
  let all = List.concat_map (fun name -> List.map (follow name) queries) names in
  fun step -> List.iter (fun is_right -> is_right step) all

let all_heard db =
  let of_ name =
    let heard, wait = Eio.Promise.create () in
    Engine.fence (Engine.collection db name) (Eio.Promise.resolve wait);
    Eio.Promise.await heard
  in
  List.iter of_ names

let next = ref 0

(* one thing, of which all is done or, if it is refused, nothing *)
let something db =
  let name = pick names in
  let c = Engine.collection db name in
  let write ?tx n =
    let id = d [ ("_id", i (Random.int 40)) ] in
    match Random.int 5 with
    | 0 -> ignore (Engine.remove db ?tx ~multi:false c id)
    | 1 -> ignore (Engine.update db ?tx c ~multi:true ~upsert:false (d [ ("n", i (Random.int 10)) ]) (d [ ("$inc", d [ ("n", i 1) ]) ]))
    | _ -> ignore (Engine.update db ?tx c ~multi:false ~upsert:true id (set [ ("n", i (Random.int 10)); ("by", i n) ]))
  in
  let into = [ d [ ("$match", d [ ("n", d [ ("$gt", i (Random.int 5)) ]) ]) ]; d [ ("$out", s (pick names)) ] ] in
  let merged = [ d [ ("$set", d [ ("n", i (Random.int 10)) ]) ]; d [ ("$merge", d [ ("into", s (pick names)); ("whenMatched", s (pick [ "merge"; "replace" ])) ]) ] ] in
  match Random.int 16 with
  | 0 -> Engine.drop_collection db name; "a drop"
  | 1 -> Engine.rename_collection db name ~replace:(Random.bool ()) ~into:(pick names); "a rename"
  | 2 -> Engine.cap db c ~size:(200 + Random.int 2000); "cap"
  | 3 | 4 -> ignore (Engine.aggregate db c into); "$out"
  | 5 -> ignore (Engine.aggregate db c merged); "$merge"
  | 6 -> index db c [ (pick [ "n"; "by" ], pick [ up; down ]) ]; "an index"
  | 7 -> Option.iter (fun (k : Query.Key.spec) -> Engine.drop_index db c ~name:k.name) (List.nth_opt (Engine.indexes c) 0); "the end of an index"
  | 8 ->
    (* too many to keep them all in memory *)
    Engine.together db (fun tx -> for _ = 1 to 1100 do incr next; ignore (Engine.insert db ~tx c (doc (1000 + !next) [ ("n", i (!next mod 10)) ])) done);
    ignore (Engine.remove db c (d [ ("n", d [ ("$gt", i 6) ]) ]));
    "many"
  | 9 -> Engine.together db ~alone:true (fun tx -> write ~tx 1; Engine.drop_collection db ~tx name); "a write and a drop"
  | 10 -> ignore (Engine.remove db c (d [ ("n", d [ ("$gt", i 3) ]) ])); "fewer"
  | _ -> Engine.together db (fun tx -> for n = 1 to 1 + Random.int 5 do write ~tx n done); "some writes"

let everything db ~steps after =
  for n = 1 to steps do
    let what = try something db with Query.Refused.Refused (n, _) -> Printf.sprintf "what was refused with %d" n in
    if n mod 3 = 0 then after (Printf.sprintf "step %d, %s" n what)
  done

let%test_unit "whatever happens to whole collections" =
  for seed = 1 to 12 do
    Random.init seed;
    with_db (fun db ->
        let are_right = mirrors db in
        everything db ~steps:60 (fun step -> all_heard db; are_right step))
  done

let same_as db copy step =
  let of_ db name = let c = Engine.collection db name in (Engine.find db c ~sort:(d [ ("_id", up) ]) all, List.sort compare (Engine.index_names c)) in
  List.iter
    (fun name ->
      let docs, indexes = of_ db name and docs', indexes' = of_ copy name in
      check_docs (Printf.sprintf "the copy of %s after %s" name step) docs docs';
      check (Printf.sprintf "the indexes of %s after %s" name step) (indexes = indexes');
      check_docs (Printf.sprintf "%s counted by an index after %s" name step) [ i (count_of docs) ] [ i (Engine.count copy (Engine.collection copy name) (d [ ("n", d [ ("$gte", i 0) ]) ])) ])
    names;
  check_eq "nothing else is there" ~show:(String.concat ",") ~expected:(Engine.collection_names db) ~got:(Engine.collection_names copy)

let%test_unit "and a copy that follows the log, with observers of its own" =
  for seed = 21 to 26 do
    Random.init seed;
    with_db ~log:logged (fun db ->
        Eio.Switch.run (fun sw ->
            using ~sw (fun copy ->
                let replica = Replica.create copy and are_right = mirrors copy in
                let pull ~after = Option.map fst (Engine.oplog_read db ~after 50) in
                everything db ~steps:60 (fun step ->
                    while Replica.step replica ~pull > 0 do () done;
                    same_as db copy step;
                    all_heard copy;
                    are_right ("the copy's " ^ step)))))
  done
