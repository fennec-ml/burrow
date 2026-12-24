(* Live queries on a collection in memory: that they show what a find would give, whatever is written, whoever comes and goes. *)
open Burrow_core
module C = Minimongo

let d = Bson.doc
let i = Bson.int
let l = Bson.array
let check_eq = Hunt_unit.check_eq

(* someone who observes, with what he has been told of. Being told of what cannot be is an error *)
type view = { query : Backend.query; shown : (string, Bson.t) Hashtbl.t; told : int ref; stop : unit -> unit }

let by_fields c query =
  let shown = Hashtbl.create 16 and told = ref 0 in
  let known id = if not (Hashtbl.mem shown id) then Hunt_unit.check (id ^ " is known") false in
  let h =
    C.observe_changes (C.of_query c query)
      ~added:(fun id doc -> incr told; Hunt_unit.check (id ^ " is new") (not (Hashtbl.mem shown id)); Hashtbl.replace shown id doc)
      ~changed:(fun id set cleared ->
        incr told;
        known id;
        Hashtbl.replace shown id (Query.Diff.merge_doc (Hashtbl.find shown id) ~updated:(Bson.fields set) ~removed:cleared))
      ~removed:(fun id -> incr told; known id; Hashtbl.remove shown id)
      ()
  in
  { query; shown; told; stop = h.stop }

let by_document c query =
  let shown = Hashtbl.create 16 and told = ref 0 in
  let h =
    C.observe (C.of_query c query)
      ~added:(fun doc -> incr told; Hashtbl.replace shown (Query.Diff.doc_id doc) doc)
      ~changed:(fun now was ->
        incr told;
        Hunt_unit.check "as it was" (Bson.same was (Hashtbl.find shown (Query.Diff.doc_id was)));
        Hashtbl.replace shown (Query.Diff.doc_id now) now)
      ~removed:(fun was -> incr told; Hashtbl.remove shown (Query.Diff.doc_id was))
      ()
  in
  { query; shown; told; stop = h.stop }

let sorted doc = Bson.to_string (Document (List.sort compare (List.remove_assoc "_id" (Bson.fields doc))))
let state view = List.sort compare (Hashtbl.fold (fun id doc all -> (id, sorted doc) :: all) view.shown [])
let found c query = List.sort compare (List.map (fun doc -> (Query.Diff.doc_id doc, sorted doc)) (C.fetch (C.of_query c query)))

let queries =
  let q = Backend.query in
  let by dir = d [ ("n", i dir) ] in
  [ q (); q ~selector:(d [ ("room", i 1) ]) (); q ~selector:(d [ ("room", i 2) ]) ~fields:(d [ ("n", i 1) ]) ();
    q ~selector:(d [ ("n", d [ ("$gt", i 5) ]) ]) (); q ~selector:(d [ ("room", d [ ("$in", l [ i 1; i 3 ]) ]) ]) ~fields:(d [ ("room", i 0) ]) ();
    q ~sort:(by 1) ~limit:3 (); q ~sort:(by (-1)) ~limit:1 (); q ~selector:(d [ ("room", i 1) ]) ~sort:(by (-1)) ~skip:2 ~limit:4 ();
    q ~sort:(by 1) ~skip:3 (); q ~limit:5 (); q ~skip:4 (); q ~sort:(d [ ("$natural", i (-1)) ]) ~limit:4 (); q ~sort:(by 1) ~skip:2 ~limit:max_int ();
    q ~selector:(d [ ("room", i 2) ]) ~sort:(d [ ("n", i 1); ("m", i (-1)) ]) ~limit:15 ~fields:(d [ ("m", i 1) ]) ();
    q ~selector:(d [ ("$or", l [ d [ ("room", i 1) ]; d [ ("m", i 2) ] ]) ]) ~sort:(by 1) ~limit:2 ();
    (* as many as there can be, and what is more than an integer when it is added to that *)
    q ~sort:(by 1) ~skip:3 ~limit:max_int (); q ~sort:(by (-1)) ~skip:max_int ~limit:(max_int - 1) (); q ~sort:(by 1) ~limit:max_int () ]

(* how many messages lead from one to the other *)
let least was now =
  List.length (List.filter (fun (id, _) -> not (List.mem_assoc id now)) was) + List.length (List.filter (fun one -> not (List.mem one was)) now)

let%test_unit "every query shows what a find gives, after every write, and hears no more of it than it has to" =
  let random = Random.State.make [| 11 |] in
  let any n = Random.State.int random n in
  let c = C.create () in
  let fields () = [ ("room", i (any 4)); ("n", i (any 12)); ("m", i (any 4)) ] in
  let one () = d [ ("_id", i (any 40)) ] in
  let write () =
    match any 10 with
    | 0 | 1 | 2 | 3 -> C.put c (d (("_id", i (any 40)) :: fields ()))
    | 4 | 5 -> ignore (C.update c (one ()) (d [ ("$set", d [ ("n", i (any 12)) ]) ]))
    | 6 -> ignore (C.update c (one ()) (d [ ("$unset", d [ ("m", i 1) ]) ]))
    | 7 -> ignore (C.update c ~multi:true (d [ ("room", i (any 4)) ]) (d [ ("$inc", d [ ("m", i 1) ]) ]))
    | 8 -> ignore (C.remove c (one ()))
    | _ ->
      let draft = C.draft c in
      ignore (C.remove (C.view draft) (d [ ("n", i (any 12)) ]));
      for _ = 1 to 3 do C.put (C.view draft) (d (("_id", i (any 40)) :: fields ())) done;
      ignore (C.publish [ draft ])
  in
  let views = ref [] in
  for round = 1 to 1500 do
    if any 5 = 0 && List.length !views < 25 then
      views := (if any 2 = 0 then by_fields else by_document) c (List.nth queries (any (List.length queries))) :: !views;
    if any 12 = 0 && !views <> [] then begin
      let gone = List.nth !views (any (List.length !views)) in
      gone.stop ();
      views := List.filter (( != ) gone) !views
    end;
    let before = List.map (fun v -> v.told := 0; (v, state v)) !views in
    write ();
    List.iter
      (fun (v, was) ->
        let got = state v and expected = found c v.query in
        check_eq "as few messages as can be" ~expected:(least was got) ~got:!(v.told);
        if got <> expected then
          Hunt_unit.check_eq (Printf.sprintf "round %d, sort %s skip %d limit %d" round (Bson.to_string v.query.sort) v.query.skip v.query.limit) ~expected ~got)
      before
  done;
  List.iter (fun v -> v.stop ()) !views

let%test_unit "what is undone goes before it comes back, also where it was inserted anew" =
  let c = C.create () in
  let doc id n = d [ ("_id", i id); ("n", i n) ] in
  List.iter (C.put c) [ doc 1 1; doc 2 2 ];
  let views = [ by_fields c (Backend.query ()); by_document c (Backend.query ~limit:2 ()) ] in
  let before = C.tx_snapshot c in
  ignore (C.remove c (d [ ("_id", i 1) ]));
  C.put c (doc 1 7);
  C.put c (doc 3 3);
  C.tx_restore c before;
  List.iter (fun v -> check_eq "as it was" ~expected:(found c v.query) ~got:(state v); v.stop ()) views

let%test_unit "a document that cannot be sorted is not shown as long as that is so" =
  let c = C.create () in
  let put id a b = C.put c (d [ ("_id", i id); ("a", a); ("b", b) ]) in
  List.iter (fun id -> put id (i id) (i 0)) [ 1; 2; 3; 4 ];
  let view = by_fields c (Backend.query ~sort:(d [ ("a", i 1); ("b", i 1) ]) ~limit:3 ()) in
  let shows what ids = check_eq what ~expected:ids ~got:(List.map fst (state view)) in
  shows "all can be" [ "1"; "2"; "3" ];
  put 2 (l [ i 1; i 2 ]) (l [ i 1 ]);
  shows "two arrays side by side" [ "1"; "3"; "4" ];
  put 2 (l [ i 1; i 2 ]) (i 1);
  shows "one is enough of them" [ "1"; "2"; "3" ];
  view.stop ();
  let alone = by_fields c (Backend.query ~selector:(d [ ("_id", i 1) ]) ~sort:(d [ ("a", i 1); ("b", i 1) ]) ()) in
  put 1 (l [ i 1 ]) (l [ i 1 ]);
  check_eq "what is looked up by its _id is not sorted" ~expected:(found c alone.query) ~got:(state alone);
  alone.stop ()

let counting c query =
  let reads = ref 0 in
  let live = Live.create () in
  let read q () = incr reads; (0, Seq.mapi (fun at doc -> (at, doc)) (List.to_seq (C.fetch (C.of_query c q)))) in
  (live, reads, fun tell -> Live.observe live ~read query tell)

let%test_unit "what is shown and sorted by is read, and no more" =
  let asked (query : Backend.query) =
    let fields = ref Bson.Null in
    let read (q : Backend.query) = fields := q.fields; fun () -> (0, Seq.empty) in
    Live.observe (Live.create ()) ~read query ignore ();
    !fields
  in
  let shows what ~expected query = check_eq what ~expected:(List.map (fun name -> (name, i 1)) expected) ~got:(Bson.fields (asked query)) in
  let names = d [ ("name", i 1); ("home.city", i 1) ] in
  shows "all of it" ~expected:[] (Backend.query ~sort:(d [ ("n", i 1) ]) ());
  shows "the fields and the _id" ~expected:[ "_id"; "home"; "name" ] (Backend.query ~fields:names ());
  shows "the _id though it is not shown" ~expected:[ "_id"; "n" ] (Backend.query ~fields:(d [ ("_id", i 0); ("n", i 1) ]) ());
  shows "what a window is sorted by" ~expected:[ "_id"; "at"; "home"; "name" ] (Backend.query ~fields:names ~sort:(d [ ("at.hour", i (-1)) ]) ~limit:3 ());
  shows "for all but one field all of it" ~expected:[] (Backend.query ~fields:(d [ ("name", i 0) ]) ());
  shows "for the element that was found all of it" ~expected:[] (Backend.query ~selector:(d [ ("tags", i 3) ]) ~fields:(d [ ("tags.$", i 1) ]) ())

let written ?before ?after at id place = Live.Written (at, [ { id = i id; place; is_new = before = None; before; after } ])

let%test_unit "the same query is one, however many observe it" =
  let c = C.create () in
  List.iter (fun n -> ignore (C.insert c (d [ ("_id", i n); ("n", i n) ]))) (List.init 30 Fun.id);
  let live, reads, observe = counting c (Backend.query ~sort:(d [ ("n", i 1) ]) ~limit:5 ()) in
  let told = Array.make 100 0 in
  let stops = List.init 100 (fun who -> observe (fun _ -> told.(who) <- told.(who) + 1)) in
  check_eq "read once" ~expected:1 ~got:!reads;
  check_eq "each has all" ~expected:500 ~got:(Array.fold_left ( + ) 0 told);
  Fanout.publish (Live.fan live) (written 1 ~after:(d [ ("_id", i 77); ("n", i (-1)) ]) 77 77);
  check_eq "one out, one in, for each" ~expected:700 ~got:(Array.fold_left ( + ) 0 told);
  check_eq "nothing is read for that" ~expected:1 ~got:!reads;
  List.iter (fun stop -> stop (); stop ()) stops;
  check_eq "nobody listens any more" ~expected:0 ~got:(Fanout.count (Live.fan live))

let%test_unit "a window is read again only when it has lost more than was kept behind it" =
  let c = C.create () in
  let doc n = d [ ("_id", i n); ("n", i n) ] in
  List.iter (fun n -> ignore (C.insert c (doc n))) (List.init 100 Fun.id);
  let live, reads, observe = counting c (Backend.query ~sort:(d [ ("n", i 1) ]) ~limit:20 ()) in
  let shown = Hashtbl.create 32 in
  let stop = observe (Observer.by_fields ~added:(fun id _ -> Hashtbl.replace shown id ()) ~changed:(fun _ _ _ -> ()) ~removed:(Hashtbl.remove shown)) in
  let remove n =
    ignore (C.remove c (d [ ("_id", i n) ]));
    Fanout.publish (Live.fan live) (written (n + 1) ~before:(doc n) n n)
  in
  List.iter remove (List.init 20 Fun.id);
  check_eq "still from the first reading" ~expected:1 ~got:!reads;
  remove 20;
  check_eq "now it is read" ~expected:2 ~got:!reads;
  check_eq "and full" ~expected:20 ~got:(Hashtbl.length shown);
  Hunt_unit.check "with the first ones" (List.for_all (fun n -> Hashtbl.mem shown (string_of_int n)) (List.init 20 (fun n -> n + 21)));
  stop ()

(* As from a server, which does not say how a document was, and tells of a change some time after it can be read: with the
   document as it was then or, if it is [looked_up], as it is when the news is sent. *)
let behind ~looked_up =
  let random = Random.State.make [| 3 |] in
  let any n = Random.State.int random n in
  let live = Live.create ~remember:true () in
  let docs = Hashtbl.create 16 and time = ref 0 and on_their_way = Queue.create () in
  let query = Backend.query ~selector:(d [ ("room", i 1) ]) () in
  let limited = Backend.query ~selector:(d [ ("room", i 1) ]) ~sort:(d [ ("n", i 1); ("_id", i 1) ]) ~limit:3 () in
  let all () = List.map snd (List.sort compare (Hashtbl.fold (fun id doc all -> (id, doc) :: all) docs [])) in
  let find (q : Backend.query) =
    let c = C.create () in
    List.iter (fun doc -> ignore (C.insert c doc)) (all ());
    C.fetch (C.of_query c q)
  in
  let write () =
    let id = any 12 in
    incr time;
    if any 4 = 0 then Hashtbl.remove docs id else Hashtbl.replace docs id (d [ ("_id", i id); ("room", i (any 2)); ("n", i (any 6)); ("at", i !time) ]);
    Queue.add (!time, id, Hashtbl.find_opt docs id) on_their_way
  in
  let hear () =
    match Queue.take_opt on_their_way with
    | None -> ()
    | Some (at, id, doc) ->
      let after = if looked_up then Hashtbl.find_opt docs id else doc in
      Fanout.publish (Live.fan live) (written ?after at id Observer.nowhere)
  in
  (* and much can happen until the answer is there *)
  let read q () =
    let found = (!time, Seq.map (fun doc -> (Observer.nowhere, doc)) (List.to_seq (find q))) in
    for _ = 1 to any 4 do if any 2 = 0 then write () else hear () done;
    found
  in
  let observe query =
    let shown = Hashtbl.create 16 and seen = Hashtbl.create 16 in
    let show doc =
      let id = Query.Diff.doc_id doc and at = Option.get (Bson.get_int doc "at") in
      Hunt_unit.check "never as it was before" (at >= Option.value ~default:0 (Hashtbl.find_opt seen id));
      Hashtbl.replace seen id at;
      Hashtbl.replace shown id doc
    in
    let stop =
      Live.observe live ~known:(fun _ -> Queue.is_empty on_their_way) ~read query
        (Observer.by_document
           ~added:(fun doc -> Hunt_unit.check "is new" (not (Hashtbl.mem shown (Query.Diff.doc_id doc))); show doc)
           ~changed:(fun now _ -> show now)
           ~removed:(fun was -> Hunt_unit.check "was there" (Hashtbl.mem shown (Query.Diff.doc_id was)); Hashtbl.remove shown (Query.Diff.doc_id was)))
    in
    (query, shown, stop)
  in
  let views = ref [] in
  for round = 1 to 3000 do
    for _ = 0 to any 4 do write () done;
    if any 3 = 0 && List.length !views < 20 then views := observe (if any 2 = 0 then query else limited) :: !views;
    for _ = 0 to any 5 do hear () done;
    if any 10 = 0 then begin
      while not (Queue.is_empty on_their_way) do hear () done;
      List.iter
        (fun (query, shown, _) ->
          let got = List.sort compare (Hashtbl.fold (fun id doc all -> (id, Bson.to_string doc) :: all) shown []) in
          let expected = List.sort compare (List.map (fun doc -> (Query.Diff.doc_id doc, Bson.to_string doc)) (find query)) in
          if got <> expected then check_eq (Printf.sprintf "round %d" round) ~expected ~got)
        !views
    end;
    if any 20 = 0 then begin
      List.iter (fun (_, _, stop) -> stop ()) !views;
      views := []
    end
  done

let%test_unit "one who begins while the news are behind is told nothing twice, and misses nothing" = behind ~looked_up:false
let%test_unit "nor where the documents are looked up" = behind ~looked_up:true

let%test_unit "one that raises is told of the rest" =
  let c = C.create () in
  let told = ref [] in
  let h = C.observe_changes (C.find c ~sort:(d [ ("n", i 1) ]) ~limit:1 ()) ~removed:(fun _ -> failwith "no") ~added:(fun id _ -> told := id :: !told) () in
  List.iter (fun n -> ignore (C.insert c (d [ ("_id", i n); ("n", i n) ]))) [ 3; 2; 1 ];
  h.stop ();
  check_eq "each that came" ~expected:[ "3"; "2"; "1" ] ~got:(List.rev !told)

let%test_unit "what is written while the first one reads is told once" =
  List.iter
    (fun limit ->
      let live = Live.create () in
      let doc n = d [ ("_id", i n) ] in
      let read _ () =
        Fanout.publish (Live.fan live) (written 5 ~after:(doc 5) 5 5);
        Fanout.publish (Live.fan live) (written 6 ~after:(doc 6) 6 6);
        (5, Seq.return (5, doc 5))
      in
      let told = ref [] in
      let stop = Live.observe live ~read (Backend.query ~limit ()) (Observer.by_document ~added:(fun doc -> told := Query.Diff.doc_id doc :: !told) ~changed:(fun _ _ -> ()) ~removed:ignore) in
      check_eq (Printf.sprintf "with the limit %d" limit) ~expected:[ "5"; "6" ] ~got:(List.rev !told);
      stop ())
    [ 0; 3 ]

let%test_unit "what goes while the first one reads it does not stay" =
  let live = Live.create ~remember:true () in
  let read _ () = Fanout.publish (Live.fan live) (written 5 1 0); (4, Seq.return (Observer.nowhere, d [ ("_id", i 1); ("room", i 1) ])) in
  let shown = ref 0 in
  let stop = Live.observe live ~read (Backend.query ~selector:(d [ ("room", i 1) ]) ()) (Observer.by_document ~added:(fun _ -> incr shown) ~changed:(fun _ _ -> ()) ~removed:(fun _ -> decr shown)) in
  check_eq "gone" ~expected:0 ~got:!shown;
  stop ()

(* Another domain is telling of a change, and is held up by whom it tells: it is not over, and nothing comes after it. *)
let%test_unit "one who read before a change that is being told hears of it too" =
  let empty _ () = (0, Seq.empty) in
  let while_telling first second =
    let live = Live.create ~remember:true () in
    let telling = Semaphore.Binary.make false and go_on = Semaphore.Binary.make false in
    let observe name tell = Live.observe live ~read:empty (Backend.query ~fields:(d [ (name, i 1) ]) ()) tell in
    let hold_up _ = Semaphore.Binary.release telling; Semaphore.Binary.acquire go_on in
    let stops = List.map (fun name -> observe name (if name = "slow" then hold_up else ignore)) [ first; second ] in
    let writer = Domain.spawn (fun () -> Fanout.publish (Live.fan live) (written 1 ~after:(d [ ("_id", i 1) ]) 1 1)) in
    Semaphore.Binary.acquire telling;
    let told = ref 0 in
    let stop = observe "quick" (fun _ -> incr told) in
    Semaphore.Binary.release go_on;
    Domain.join writer;
    check_eq "told once" ~expected:1 ~got:!told;
    List.iter (fun stop -> stop ()) (stop :: stops)
  in
  while_telling "quick" "slow";
  while_telling "slow" "quick"

let%test_unit "nothing is left of documents that have passed by" =
  let live = Live.create ~remember:true () in
  let size () = Obj.reachable_words (Obj.repr live) in
  let doc n = d [ ("_id", i n); ("n", i n) ] in
  let read found _ () = (0, List.to_seq found) in
  let stop = Live.observe live ~read:(read []) (Backend.query ~sort:(d [ ("n", i (-1)) ]) ~limit:10 ()) ignore in
  let pass n = Fanout.publish (Live.fan live) (written n ~after:(doc n) n n) in
  List.iter pass (List.init 100 succ);
  let after_some = size () in
  List.iter pass (List.init 5000 (fun n -> n + 101));
  Hunt_unit.check "no more than after the first hundred" (size () < after_some + 1000);
  let all = List.init 5000 (fun n -> (Observer.nowhere, doc n)) in
  let stop_all = Live.observe live ~read:(read all) (Backend.query ()) ignore in
  Hunt_unit.check "all of them" (size () > after_some + 50_000);
  stop_all ();
  Hunt_unit.check "nor when a query has gone that showed them all" (size () < after_some + 10_000);
  stop ()

let%test_unit "an observer may write, observe and stop" =
  let c = C.create () in
  let inner = ref 0 in
  let stop = ref ignore in
  let h =
    C.observe_changes (C.find c ~limit:3 ())
      ~added:(fun id _ ->
        if id = "1" then begin
          ignore (C.insert c (d [ ("_id", i 2) ]));
          let h = C.observe_changes (C.find c ~limit:3 ()) ~added:(fun _ _ -> incr inner) () in
          stop := h.stop
        end;
        if id = "3" then !stop ())
      ()
  in
  List.iter (fun n -> ignore (C.insert c (d [ ("_id", i n) ]))) [ 1; 3; 4 ];
  check_eq "the inner one was told of two" ~expected:2 ~got:!inner;
  h.stop ()
