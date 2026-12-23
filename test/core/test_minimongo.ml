open Burrow_core
module C = Minimongo
open Query

let d = Bson.doc
let i = Bson.int

let vals docs =
  List.filter_map (fun x -> match Bson.get x "v" with Some (Bson.Int n) -> Some n | _ -> None) docs

let%prop "insert then find finds the document" = fun (n : int) ->
  let c = C.create () in
  let _ = C.insert c (d [ ("v", i n) ]) in
  C.count (C.find c ~selector:(d [ ("v", i n) ]) ()) = 1
let%prop "insert then remove leaves the collection empty" = fun (n : int) ->
  let c = C.create () in
  let _ = C.insert c (d [ ("v", i n) ]) in
  C.remove c (d [ ("v", i n) ]) = 1 && C.count (C.find c ()) = 0
let%test "insertion order is preserved across many inserts" =
  let c = C.create () in
  List.iter (fun n -> ignore (C.insert c (d [ ("v", i n) ]))) [ 0; 1; 2; 3; 4 ];
  vals (C.fetch (C.find c ())) = [ 0; 1; 2; 3; 4 ]
let%test "remove of an empty selector clears the collection" =
  let c = C.create () in
  List.iter (fun n -> ignore (C.insert c (d [ ("v", i n) ]))) [ 1; 2; 3 ];
  C.remove c (d []) = 3 && C.count (C.find c ()) = 0
let%test "remove_id removes exactly that one document, keeps the rest and their order" =
  let c = C.create () in
  let a = C.insert c (d [ ("v", i 1) ]) in
  let _ = C.insert c (d [ ("v", i 2) ]) in
  let _ = C.insert c (d [ ("v", i 3) ]) in
  C.remove_id c a (* present → true *)
  && (not (C.remove_id c a)) (* already gone → false *)
  && vals (C.fetch (C.find c ())) = [ 2; 3 ]
let%test "find_one and is_empty" =
  let c = C.create () in
  C.is_empty (C.find c ())
  &&
  (let _ = C.insert c (d [ ("v", i 1) ]) in
   (not (C.is_empty (C.find c ())))
   && match C.find_one c ~selector:(d [ ("v", i 1) ]) () with Some _ -> true | None -> false)
let%test "update $set mutates the stored document" =
  let c = C.create () in
  let id = C.insert c (d [ ("v", i 1) ]) in
  let _ = C.update c (d [ ("_id", Bson.str id) ]) (d [ ("$set", d [ ("v", i 2) ]) ]) in
  (match C.find_one c ~selector:(d [ ("_id", Bson.str id) ]) () with
   | Some doc -> Bson.get doc "v" = Some (Bson.Int 2)
   | None -> false)
let%test "new fields come in the order of their names, and numbers in that of their size" =
  let c = C.create () in
  let one = i 1 in
  let _ = C.insert c (d [ ("_id", one); ("z", one) ]) in
  (* which a program in JavaScript cannot ask, for its objects have an order of their own for these names *)
  let _ = C.update c (d []) (d [ ("$set", d [ ("b", one); ("10", one); ("9", one); ("B", one) ]) ]) in
  List.map fst (Bson.fields (List.hd (C.fetch (C.find c ())))) = [ "_id"; "z"; "9"; "10"; "B"; "b" ]
let%test "an empty timestamp in a document that is written whole becomes the time, if it is at the top" =
  Calendar.now := (fun () -> 7_000L);
  let empty = Bson.Timestamp { t = 0; i = 0 } in
  let doc = d [ ("t", empty); ("in", d [ ("t", empty) ]) ] in
  let c = C.create () in
  let filled () =
    let kept = List.hd (C.fetch (C.find c ())) in
    match (Bson.get kept "t", Bson.get kept "in") with
    | Some (Timestamp { t; _ }), Some inner -> if inner = d [ ("t", empty) ] then t = 7 else false
    | _ -> false
  in
  let after change = ignore (C.update c (d []) change); filled () in
  let inserted = ignore (C.insert c doc); filled () in
  let set = after (d [ ("$set", doc) ]) in
  let replaced = after doc in
  inserted && (not set) && replaced
let%test "a command has one time of day, however often its expressions ask" =
  let was = !Calendar.now and ms = ref 0L in
  Calendar.now := (fun () -> ms := Int64.succ !ms; !ms);
  let c = C.create () in
  let _ = C.insert c (d [ ("v", i 1) ]) in
  let now = Bson.str "$$NOW" in
  let _ = C.update c (d []) (Bson.array [ d [ ("$set", d [ ("made", now); ("changed", now) ]) ]; d [ ("$set", d [ ("seen", now) ]) ] ]) in
  Calendar.now := was;
  match C.fetch (C.find c ()) with
  | [ doc ] -> ( match List.map (Bson.get doc) [ "made"; "changed"; "seen" ] with [ Some (Date a); Some b; Some c ] -> b = Date a && c = b | _ -> false)
  | _ -> false
let%test "modify changes what a query finds, sort and limit included, and tells before and after" =
  let c = C.create () in
  List.iter (fun n -> ignore (C.insert c (d [ ("v", i n) ]))) [ 2; 3; 1 ];
  let top = Backend.query ~sort:(d [ ("v", i (-1)) ]) ~limit:2 () in
  let was_and_is = List.map (fun (was, is) -> (vals (Option.to_list was), vals [ is ])) (C.modify c top (d [ ("$inc", d [ ("v", i 10) ]) ])) in
  let same = C.modify c (Backend.query ~selector:(d [ ("v", i 1) ]) ()) (d [ ("$set", d [ ("v", i 1) ]) ]) in
  let made = C.modify c ~upsert:true (Backend.query ~selector:(d [ ("v", i 9) ]) ()) (d [ ("$set", d [ ("w", i 1) ]) ]) in
  was_and_is = [ ([ 3 ], [ 13 ]); ([ 2 ], [ 12 ]) ]
  && (match same with [ (Some was, is) ] -> was == is | _ -> false)
  && (match made with [ (None, is) ] -> vals [ is ] = [ 9 ] | _ -> false)
  && vals (C.fetch (C.find c ())) = [ 12; 13; 1; 9 ]
let%test "take removes what a query finds and gives it back" =
  let c = C.create () in
  List.iter (fun n -> ignore (C.insert c (d [ ("v", i n) ]))) [ 2; 3; 1 ];
  vals (C.take c (Backend.query ~sort:(d [ ("v", i 1) ]) ~limit:1 ())) = [ 1 ] && vals (C.fetch (C.find c ())) = [ 2; 3 ]
let%test "a document keeps its place, also when it is changed or comes back" =
  let c = C.create () in
  let told = ref [] in
  let ids = List.map (fun n -> C.insert c (d [ ("v", i n) ])) [ 5; 6; 7 ] in
  let _ = C.watch c (fun change -> told := change.C.place :: !told) in
  let before = C.tx_snapshot c in
  let _ = C.update c (d [ ("v", i 6) ]) (d [ ("$set", d [ ("v", i 60) ]) ]) in
  let _ = C.remove_id c (List.nth ids 2) in
  let _ = C.insert c (d [ ("v", i 8) ]) in
  C.tx_restore c before;
  let places = List.map (fun (at, x) -> (at, vals [ x ])) (C.rows (C.find c ~sort:(d [ ("v", i (-1)) ]) ())) in
  List.rev !told = [ 1; 2; 3; 1; 2; 3 ] && places = [ (2, [ 7 ]); (1, [ 6 ]); (0, [ 5 ]) ]

let set_v n = d [ ("$set", d [ ("v", i n) ]) ]
let all c = vals (C.fetch (C.find c ~sort:(d [ ("v", i 1) ]) ()))

let%test "a draft: nobody sees it, then all of it is there at once" =
  let c = C.create () and told = ref [] in
  List.iter (fun n -> ignore (C.insert c (d [ ("v", i n) ]))) [ 1; 2; 3 ];
  let _ = C.watch c (fun change -> told := (change.C.op, change.place) :: !told) in
  let draft = C.draft c in
  let mine = C.view draft in
  ignore (C.insert mine (d [ ("v", i 4) ]));
  ignore (C.update mine (d [ ("v", i 1) ]) (set_v 10));
  ignore (C.update mine (d [ ("v", i 10) ]) (set_v 11));
  ignore (C.remove mine (d [ ("v", i 2) ]));
  ignore (C.insert mine (d [ ("v", i 5) ]));
  ignore (C.remove mine (d [ ("v", i 5) ]));
  let before = (all c, !told) in
  before = ([ 1; 2; 3 ], []) && all mine = [ 3; 4; 11 ] && C.publish [ draft ] && all c = [ 3; 4; 11 ]
  && List.rev !told = [ (Insert, 3); (Update, 0); (Update, 0); (Remove, 1); (Insert, 4); (Remove, 4) ]

let%test "a draft keeps what others have written meanwhile, and gives way where they were first" =
  let c = C.create () in
  C.ensure_index c ~name:"v" ~keys:(d [ ("v", i 1) ]) ~unique:true ~sparse:false;
  List.iter (fun n -> ignore (C.insert c (d [ ("v", i n) ]))) [ 1; 2; 3 ];
  let try_ mine others =
    let draft = C.draft c in
    mine (C.view draft);
    others ();
    let published = C.publish [ draft ] in
    (published, all c)
  in
  let set was is c = ignore (C.update c (d [ ("v", i was) ]) (set_v is)) in
  let add n c = ignore (C.insert c (d [ ("v", i n) ])) in
  try_ (fun c -> set 1 10 c; add 20 c) (fun () -> set 3 30 c; add 40 c) = (true, [ 2; 10; 20; 30; 40 ])
  && try_ (fun c -> set 2 5 c; set 10 2 c) (fun () -> add 50 c) = (true, [ 2; 5; 20; 30; 40; 50 ])
  && try_ (set 5 6) (fun () -> set 5 7 c) = (false, [ 2; 7; 20; 30; 40; 50 ])
  && try_ (add 8) (fun () -> add 8 c) = (false, [ 2; 7; 8; 20; 30; 40; 50 ])
  && try_ (set 7 9) (fun () -> ignore (C.remove c (d [ ("v", i 7) ]))) = (false, [ 2; 8; 20; 30; 40; 50 ])
  && try_ (add 9) (fun () -> C.set_validator c (Some (d [ ("v", d [ ("$lt", i 9) ]) ]))) = (false, [ 2; 8; 20; 30; 40; 50 ])

let%test "drafts of several collections go together or not at all" =
  let a = C.create () and b = C.create () in
  ignore (C.insert b (d [ ("v", i 1) ]));
  let da = C.draft a and db = C.draft b in
  ignore (C.insert (C.view da) (d [ ("v", i 1) ]));
  ignore (C.update (C.view db) (d []) (set_v 2));
  ignore (C.update b (d []) (set_v 3));
  let refused = not (C.publish [ da; db ]) && all a = [] && all b = [ 3 ] in
  C.overwrite db;
  refused && all b = [ 2 ]
let%test "_id point-lookup fast path agrees with the scan (hit, miss, and extra-field cases)" =
  let c = C.create () in
  let id = C.insert c (d [ ("v", i 1) ]) in
  let _ = C.insert c (d [ ("v", i 2) ]) in
  (* hit: a bare {_id} selector finds exactly the one doc *)
  (match C.find_one c ~selector:(d [ ("_id", Bson.str id) ]) () with
   | Some doc -> Bson.get doc "v" = Some (Bson.Int 1)
   | None -> false)
  && C.count (C.find c ~selector:(d [ ("_id", Bson.str id) ]) ()) = 1
  (* miss: an unknown id finds nothing *)
  && C.count (C.find c ~selector:(d [ ("_id", Bson.str "deadbeef") ]) ()) = 0
  (* extra field ⇒ NOT a pure point selector ⇒ still scanned and filtered correctly *)
  && C.count (C.find c ~selector:(d [ ("_id", Bson.str id); ("v", i 99) ]) ()) = 0
  && C.count (C.find c ~selector:(d [ ("_id", Bson.str id); ("v", i 1) ]) ()) = 1
  (* operator-valued _id ⇒ NOT a point selector ⇒ scanned via the matcher *)
  && C.count (C.find c ~selector:(d [ ("_id", d [ ("$exists", Bson.Bool true) ]) ]) ()) = 2

let%test "unique index: insert collision, remove frees the key, update retargets the key" =
  let c = C.create () in
  C.ensure_index c ~name:"u" ~keys:(d [ ("email", i 1) ]) ~unique:true ~sparse:false;
  let id_a = C.insert c (d [ ("email", Bson.str "a") ]) in
  let collision = (try ignore (C.insert c (d [ ("email", Bson.str "a") ])); false with Refused.Refused (11000, _) -> true) in
  let _ = C.remove_id c id_a (* "a" is free again *) in
  let reusable = (try ignore (C.insert c (d [ ("email", Bson.str "a") ])); true with Refused.Refused (11000, _) -> false) in
  let _ = C.insert c (d [ ("email", Bson.str "b") ]) in
  let upd_collide =
    try ignore (C.update c (d [ ("email", Bson.str "b") ]) (d [ ("$set", d [ ("email", Bson.str "a") ]) ])); false
    with Refused.Refused (11000, _) -> true
  in
  let upd_ok =
    try ignore (C.update c (d [ ("email", Bson.str "b") ]) (d [ ("$set", d [ ("email", Bson.str "c") ]) ])); true
    with Refused.Refused (11000, _) -> false
  in
  let b_free = (try ignore (C.insert c (d [ ("email", Bson.str "b") ])); true with Refused.Refused (11000, _) -> false) in
  let c_taken = (try ignore (C.insert c (d [ ("email", Bson.str "c") ])); false with Refused.Refused (11000, _) -> true) in
  collision && reusable && upd_collide && upd_ok && b_free && c_taken

let%test "ensure_index reserves keys already present in the store" =
  let c = C.create () in
  let _ = C.insert c (d [ ("email", Bson.str "z") ]) in
  C.ensure_index c ~name:"u2" ~keys:(d [ ("email", i 1) ]) ~unique:true ~sparse:false;
  (try ignore (C.insert c (d [ ("email", Bson.str "z") ])); false with Refused.Refused (11000, _) -> true)

let%test "sparse unique index: docs that omit the field never collide on the missing key; present values stay unique" =
  let c = C.create () in
  C.ensure_index c ~name:"uemail" ~keys:(d [ ("email", i 1) ]) ~unique:true ~sparse:true;
  (* several docs with NO email coexist — a NON-sparse unique index would reject the 2nd as a null collision *)
  let _ = C.insert c (d [ ("name", Bson.str "a") ]) in
  let _ = C.insert c (d [ ("name", Bson.str "b") ]) in
  let absent_ok = (try ignore (C.insert c (d [ ("name", Bson.str "c") ])); true with Refused.Refused (11000, _) -> false) in
  (* present values are still unique *)
  let _ = C.insert c (d [ ("email", Bson.str "x") ]) in
  let present_collides = (try ignore (C.insert c (d [ ("email", Bson.str "x") ])); false with Refused.Refused (11000, _) -> true) in
  absent_ok && present_collides

let%test "upsert seeds embedded-document equality fields" =
  let c = C.create () in
  let _ = C.update c ~upsert:true (d [ ("profile", d [ ("name", Bson.str "x") ]) ]) (d [ ("$set", d [ ("ok", i 1) ]) ]) in
  (match C.find_one c ~selector:(d [ ("profile", d [ ("name", Bson.str "x") ]) ]) () with
   | Some doc -> Bson.get doc "ok" = Some (Bson.Int 1)
   | None -> false)
let%test "observe_changes fires added on insert" =
  let c = C.create () in
  let added = ref 0 in
  let h = C.observe_changes (C.find c ()) ~added:(fun _ _ -> incr added) () in
  let _ = C.insert c (d [ ("v", i 1) ]) in
  h.C.stop ();
  !added = 1
let%test "re-entrant removal during a notification is failsafe (no exception)" =
  let c = C.create () in
  let a = C.insert c (d [ ("k", i 1) ]) in
  let _b = C.insert c (d [ ("k", i 1) ]) in
  (* when a is removed, the observer cascades a removal of a sibling that is still in the outer
     remove's snapshot — the old code raised Not_found here; total lookups make it safe. *)
  let h =
    C.watch c (fun ch ->
        if ch.C.op = C.Remove && ch.C.id = a then ignore (C.remove c (d [ ("k", i 1) ])))
  in
  let ok = try ignore (C.remove c (d [ ("k", i 1) ])); true with _ -> false in
  h.C.stop ();
  ok && C.count (C.find c ()) = 0

(* ── windowed observe: sort+limit/skip windows are maintained LIVE ── *)
let%test "windowed observe_changes: a sorted+limited window is maintained live (enter/displace/promote, no leak)" =
  let c = C.create () in
  let add id s = ignore (C.insert c (d [ ("_id", Bson.str id); ("score", i s) ])) in
  add "a" 30; add "b" 20; add "k" 10;
  let live = Hashtbl.create 8 in
  let events = ref 0 in
  let h =
    C.observe_changes (C.find c ~sort:(d [ ("score", i (-1)) ]) ~limit:3 ())
      ~added:(fun id _ -> Hashtbl.replace live id (); incr events)
      ~removed:(fun id -> Hashtbl.remove live id; incr events)
      ()
  in
  let init_ok = Hashtbl.length live = 3 in
  (* a higher-ranked doc enters → the boundary doc ("k") is displaced; the window stays at 3 *)
  add "d" 40;
  let displaced = Hashtbl.mem live "d" && (not (Hashtbl.mem live "k")) && Hashtbl.length live = 3 in
  (* a doc below the window → membership unchanged *)
  add "e" 5;
  let no_leak = Hashtbl.length live = 3 && not (Hashtbl.mem live "e") in
  (* the top doc drops out by score → it leaves, "k" promotes back in *)
  ignore (C.update c (d [ ("_id", Bson.str "a") ]) (d [ ("$set", d [ ("score", i 1) ]) ]));
  let promoted = (not (Hashtbl.mem live "a")) && Hashtbl.mem live "k" && Hashtbl.length live = 3 in
  (* removing a window doc promotes the next-best ("e" beats a=1) *)
  ignore (C.remove_id c "d");
  let refilled = (not (Hashtbl.mem live "d")) && Hashtbl.mem live "e" && Hashtbl.length live = 3 in
  h.C.stop ();
  init_ok && displaced && no_leak && promoted && refilled && !events > 0

let%test "windowed observe_changes: a skip window shifts when a doc enters ahead of it" =
  let c = C.create () in
  let add id s = ignore (C.insert c (d [ ("_id", Bson.str id); ("v", i s) ])) in
  add "one" 1; add "two" 2; add "three" 3;
  let live = Hashtbl.create 8 in
  let h =
    C.observe_changes (C.find c ~sort:(d [ ("v", i 1) ]) ~skip:1 ~limit:2 ())
      ~added:(fun id _ -> Hashtbl.replace live id ())
      ~removed:(fun id -> Hashtbl.remove live id)
      ()
  in
  (* initial window (skip the lowest): two, three *)
  let init_ok = Hashtbl.mem live "two" && Hashtbl.mem live "three" && Hashtbl.length live = 2 in
  (* a new lowest doc shifts the window: skip "zero" → window = one, two ("three" leaves, "one" enters) *)
  add "zero" 0;
  let shifted = Hashtbl.mem live "one" && Hashtbl.mem live "two" && (not (Hashtbl.mem live "three")) && Hashtbl.length live = 2 in
  h.C.stop ();
  init_ok && shifted

let%test "windowed observe_changes: a PREFIX doc's removal / selector-exit shifts a skip window" =
  (* the skipped prefix interacts with the window: removing (or selector-evicting) a prefix doc pulls
     the first window doc up into the prefix and promotes the next-below-boundary doc in *)
  let c = C.create () in
  let add id s = ignore (C.insert c (d [ ("_id", Bson.str id); ("v", i s); ("t", Bson.str "x") ])) in
  add "one" 1; add "two" 2; add "three" 3; add "four" 4; add "five" 5;
  let live = Hashtbl.create 8 in
  let h =
    C.observe_changes
      (C.find c ~selector:(d [ ("t", Bson.str "x") ]) ~sort:(d [ ("v", i 1) ]) ~skip:1 ~limit:2 ())
      ~added:(fun id _ -> Hashtbl.replace live id ())
      ~removed:(fun id -> Hashtbl.remove live id)
      ()
  in
  (* window = skip "one" → {two, three} *)
  let init_ok = Hashtbl.mem live "two" && Hashtbl.mem live "three" && Hashtbl.length live = 2 in
  (* REMOVE the prefix doc → order two,three,four,five; skip 1 → {three, four} *)
  ignore (C.remove_id c "one");
  let after_remove = Hashtbl.mem live "three" && Hashtbl.mem live "four" && (not (Hashtbl.mem live "two")) in
  (* move the NEW prefix doc ("two") out of the selector → order three,four,five; skip 1 → {four, five} *)
  ignore (C.update c (d [ ("_id", Bson.str "two") ]) (d [ ("$set", d [ ("t", Bson.str "y") ]) ]));
  let after_exit = Hashtbl.mem live "four" && Hashtbl.mem live "five" && (not (Hashtbl.mem live "three")) in
  h.C.stop ();
  init_ok && after_remove && after_exit

let%test "windowed observe_changes: boundary edges — a tie re-evaluates, an update can re-enter, a non-full window admits" =
  let c = C.create () in
  let add id s = ignore (C.insert c (d [ ("_id", Bson.str id); ("score", i s) ])) in
  add "a" 30; add "b" 20;
  let live = Hashtbl.create 8 in
  let h =
    C.observe_changes (C.find c ~sort:(d [ ("score", i (-1)) ]) ~limit:3 ())
      ~added:(fun id _ -> Hashtbl.replace live id ())
      ~removed:(fun id -> Hashtbl.remove live id)
      ()
  in
  (* the window is NOT full (2 of 3) → even the lowest doc must be admitted (no short-circuit) *)
  add "k" 1;
  let admits = Hashtbl.mem live "k" && Hashtbl.length live = 3 in
  (* a strictly-below doc with a FULL window stays out (the short-circuit path) *)
  add "low" 0;
  let stays_out = (not (Hashtbl.mem live "low")) && Hashtbl.length live = 3 in
  (* a TIE with the boundary ("k" = 1) re-evaluates safely (no corruption, window stays 3) *)
  add "tie" 1;
  let tie_safe = Hashtbl.length live = 3 in
  (* the below-boundary doc UPDATED above the top must enter (the short-circuit must not blind us) *)
  ignore (C.update c (d [ ("_id", Bson.str "low") ]) (d [ ("$set", d [ ("score", i 99) ]) ]));
  let re_enters = Hashtbl.mem live "low" && Hashtbl.length live = 3 in
  h.C.stop ();
  admits && stays_out && tie_safe && re_enters

(* ── multicore: domains hammering one collection stay linearized and uncorrupted ── *)
let%test "multicore: concurrent domain writers + a live observer — exact final state, legal transitions" =
  let c = C.create () in
  (* per-id transition legality: added → (changed* ) → removed, never out of order, tracked by the
     observer's own view (Adds/Removes balance per id) *)
  let seen : (string, int) Hashtbl.t = Hashtbl.create 64 in
  let illegal = ref 0 in
  let obs_lock = Mutex.create () in
  let on_added id =
    Mutex.lock obs_lock;
    (match Hashtbl.find_opt seen id with
    | Some n when n > 0 -> incr illegal (* added while already present *)
    | _ -> Hashtbl.replace seen id 1);
    Mutex.unlock obs_lock
  in
  let on_removed id =
    Mutex.lock obs_lock;
    (match Hashtbl.find_opt seen id with
    | Some 1 -> Hashtbl.replace seen id 0
    | _ -> incr illegal (* removed while absent *));
    Mutex.unlock obs_lock
  in
  let h = C.observe_changes (C.find c ()) ~added:(fun id _ -> on_added id) ~removed:on_removed () in
  let domains =
    List.init 4 (fun w ->
        Domain.spawn (fun () ->
            for k = 0 to 199 do
              let id = Printf.sprintf "w%d-%d" w k in
              ignore (C.insert c (d [ ("_id", Bson.str id); ("v", i k) ]));
              ignore (C.update c (d [ ("_id", Bson.str id) ]) (d [ ("$inc", d [ ("v", i 1) ]) ]));
              if k mod 2 = 0 then ignore (C.remove_id c id)
            done))
  in
  List.iter Domain.join domains;
  (* one final write from this domain becomes the drainer for anything still queued *)
  let flush = C.insert c (d [ ("_id", Bson.str "flush") ]) in
  ignore (C.remove_id c flush);
  h.C.stop ();
  (* exact survivors: per worker the odd k of 0..199 → 100 each → 400 total *)
  let final = C.count (C.find c ()) in
  let live_in_view = Hashtbl.fold (fun _ n acc -> acc + n) seen 0 in
  final = 400 && !illegal = 0 && live_in_view = 400

let%test "multicore: concurrent subscribes during a write storm see a complete snapshot+stream view" =
  let c = C.create () in
  for k = 0 to 49 do
    ignore (C.insert c (d [ ("_id", Bson.str (string_of_int k)) ]))
  done;
  let writer =
    Domain.spawn (fun () ->
        for k = 50 to 299 do
          ignore (C.insert c (d [ ("_id", Bson.str (string_of_int k)) ]))
        done)
  in
  (* subscribe mid-storm: replay + buffered stream must cover every doc exactly (dups impossible at
     this layer: an insert re-delivered after the snapshot diffs to Stayed/no-op, never added twice) *)
  let seen = Hashtbl.create 512 in
  let dup = ref 0 in
  let lk = Mutex.create () in
  let h =
    C.observe_changes (C.find c ())
      ~added:(fun id _ ->
        Mutex.lock lk;
        if Hashtbl.mem seen id then incr dup else Hashtbl.replace seen id ();
        Mutex.unlock lk)
      ()
  in
  Domain.join writer;
  (* drain stragglers by becoming the drainer once more *)
  let flush = C.insert c (d [ ("_id", Bson.str "flush") ]) in
  ignore (C.remove_id c flush);
  h.C.stop ();
  !dup = 0 && Hashtbl.length seen >= 300 (* all 300 ids seen exactly once (flush may add 1) *)

let () = exit (Hunt_unit.run ())
