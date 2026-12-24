(* Transactions beside one another: each goes on from its own moment, holds up nobody, and is told when another one was faster. *)
open Support

let doc n more = d (("_id", i n) :: more)
let by_id n = d [ ("_id", i n) ]
let count what expected got = check_eq what ~show:string_of_int ~expected ~got
let refused code = function Query.Refused.Refused (c, _) -> c = code | _ -> false
let is_refused what code f = check_raises what (refused code) (fun () -> ignore (f ()))
let change db c ?(multi = false) ?(upsert = false) selector what = Engine.update db c ~multi ~upsert selector what
let put db c n v = ignore (change db c (by_id n) (set [ ("v", i v) ]))
let v_of db c n = Option.bind (Engine.get db c (i n)) (fun bytes -> Bson.get_int (Codec.decode bytes) "v")
let shows what expected got = check_eq what ~show:(function Some n -> string_of_int n | None -> "none") ~expected ~got
let begun db = let draft = Engine.draft db in (draft, Engine.collection draft "t")
let commit draft = Engine.commit_draft draft ()

let%test_unit "it sees its moment and what it writes, and nobody else sees that" =
  with_docs [ doc 1 [ ("v", i 1) ]; doc 2 [ ("v", i 2) ] ] (fun db c ->
      index db c [ ("v", up) ];
      let draft, mine = begun db in
      put draft mine 1 10;
      ignore (Engine.insert draft mine (doc 3 [ ("v", i 3) ]));
      put db c 2 20;
      ignore (Engine.insert db c (doc 4 [ ("v", i 4) ]));
      let by_v db c v = Engine.find db c (d [ ("v", d [ ("$gte", i v) ]) ]) in
      check_ids "in it, by an index" [ "3"; "1" ] (by_v draft mine 3);
      check_ids "outside" [ "4"; "2" ] (by_v db c 3);
      shows "what others wrote is not there" (Some 2) (v_of draft mine 2);
      commit draft;
      check_ids "all of it" [ "3"; "4"; "1"; "2" ] (by_v db c 3);
      check "sound" (Check.is_sound (Engine.check db c)))

let%test_unit "one that is given up leaves nothing" =
  with_docs [ doc 1 [ ("v", i 1) ] ] (fun db c ->
      let draft, mine = begun db in
      put draft mine 1 10;
      Engine.create_collection draft (Engine.collection draft "new") ();
      Engine.end_draft draft;
      Engine.end_draft draft;
      shows "as it was" (Some 1) (v_of db c 1);
      check "no other collection" (Engine.collection_names db = [ "t" ]);
      check_raises "it is over" (function Invalid_argument _ -> true | _ -> false) (fun () -> put draft mine 1 5);
      (* what it had claimed is free *)
      let draft, mine = begun db in
      put draft mine 1 11;
      commit draft;
      check_raises "this one, too" (function Invalid_argument _ -> true | _ -> false) (fun () -> commit draft);
      shows "of the next one" (Some 11) (v_of db c 1))

let%test_unit "one that goes on after a write was refused is not committed" =
  let docs = List.init 5 (fun n -> doc n [ ("v", i n) ]) in
  with_docs docs (fun db c ->
      index ~unique:true db c [ ("v", up) ];
      let after what f =
        let draft, mine = begun db in
        put draft mine 1 10;
        is_refused what 11000 (fun () -> f draft mine);
        is_refused "the next one" 11000 (fun () -> put draft mine 2 20);
        is_refused "its end" 11000 (fun () -> commit draft);
        check_docs (what ^ " leaves nothing") docs (Engine.find db c all)
      in
      after "one that is there" (fun draft mine -> ignore (Engine.insert draft mine (doc 3 [])));
      (* the second one finds the first in its way *)
      after "a change of many" (fun draft mine -> ignore (change draft mine ~multi:true all (set [ ("v", i 9) ]))))

let%test_unit "who changes the same is told when he does" =
  with_docs [ doc 1 [ ("v", i 1) ]; doc 2 [ ("v", i 2) ]; doc 3 [ ("v", i 3) ] ] (fun db c ->
      let first, his = begun db and second, hers = begun db in
      put first his 1 10;
      put second hers 2 20;
      is_refused "what is open" 112 (fun () -> put second hers 1 11);
      Engine.end_draft second;
      let third, its = begun db in
      commit first;
      is_refused "what was committed since" 112 (fun () -> put third its 1 12);
      Engine.end_draft third;
      let fourth, its = begun db in
      put db c 3 30;
      is_refused "what the database itself has got" 112 (fun () -> ignore (Engine.remove fourth its (by_id 3)));
      Engine.end_draft fourth;
      (* and one that looks at it is not in anybody's way *)
      let fifth, its = begun db in
      shows "it reads" (Some 30) (v_of fifth its 3);
      put db c 3 31;
      put fifth its 2 21;
      commit fifth;
      check "the others are as they were told" (List.map (v_of db c) [ 1; 2; 3 ] = [ Some 10; Some 21; Some 31 ]))

let%test_unit "a document that is new to both" =
  with_docs [ doc 0 [] ] (fun db c ->
      let first, his = begun db and second, hers = begun db in
      ignore (Engine.insert first his (doc 1 []));
      is_refused "the same id" 112 (fun () -> Engine.insert second hers (doc 1 []));
      Engine.end_draft second;
      commit first;
      let third, its = begun db in
      is_refused "it is there" 11000 (fun () -> Engine.insert third its (doc 1 []));
      Engine.end_draft third;
      let fourth, its = begun db in
      ignore (Engine.insert db c (doc 2 []));
      is_refused "it is there since" 112 (fun () -> Engine.insert fourth its (doc 2 []));
      Engine.end_draft fourth)

let%test_unit "keys that are there once" =
  with_docs [ doc 1 [ ("u", i 1) ]; doc 2 [ ("u", i 2) ] ] (fun db c ->
      index ~unique:true db c [ ("u", up) ];
      let to_ db c n u = ignore (change db c (by_id n) (set [ ("u", i u) ])) in
      let first, his = begun db and second, hers = begun db in
      to_ first his 1 7;
      is_refused "two of them" 112 (fun () -> Engine.insert second hers (doc 3 [ ("u", i 7) ]));
      Engine.end_draft second;
      let third, its = begun db in
      is_refused "one that another has given up, but not yet for all" 11000 (fun () -> Engine.insert third its (doc 3 [ ("u", i 1) ]));
      Engine.end_draft third;
      commit first;
      (* two change places *)
      let draft, mine = begun db in
      to_ draft mine 1 0;
      to_ draft mine 2 7;
      to_ draft mine 1 2;
      put db c 9 9;
      commit draft;
      let has u = List.map (fun doc -> Bson.get_int doc "_id") (Engine.find db c (d [ ("u", i u) ])) in
      check "they have" (has 7 = [ Some 2 ] && has 2 = [ Some 1 ] && has 0 = []);
      (* somebody who heeds nothing was faster, before it and after it *)
      let draft, mine = begun db in
      ignore (Engine.insert db c (doc 5 [ ("u", i 50) ]));
      is_refused "since it began" 112 (fun () -> Engine.insert draft mine (doc 6 [ ("u", i 50) ]));
      Engine.end_draft draft;
      let draft, mine = begun db in
      ignore (Engine.insert draft mine (doc 7 [ ("u", i 70) ]));
      ignore (Engine.insert db c (doc 8 [ ("u", i 70) ]));
      is_refused "since it wrote" 112 (fun () -> commit draft);
      check "one has it" (has 70 = [ Some 8 ]);
      check "sound" (Check.is_sound (Engine.check db c)))

let%test_unit "what others do in the database itself is seen at the end at the latest" =
  with_docs ~log:logged [ doc 1 [ ("v", i 1) ]; doc 2 [ ("v", i 2) ] ] (fun db c ->
      let draft, mine = begun db in
      put draft mine 1 10;
      put draft mine 2 20;
      put db c 2 21;
      is_refused "at the commit" 112 (fun () -> commit draft);
      shows "nothing of it is there" (Some 1) (v_of db c 1);
      shows "and all of the other" (Some 21) (v_of db c 2);
      (* somebody who heeds it stops *)
      let draft, mine = begun db in
      put draft mine 1 11;
      let write n v = Engine.together db ~heeds:true (fun tx -> ignore (Engine.update db ~tx c ~multi:false ~upsert:false (by_id n) (set [ ("v", i v) ]))) in
      write 2 22;
      let waits = ref false in
      Eio.Fiber.both
        (fun () ->
          let rec go () = try write 1 12 with Engine.Held holder -> waits := true; Engine.await_end holder; go () in
          go ())
        (fun () -> Eio.Fiber.yield (); check "he waits" !waits; shows "for its end" (Some 1) (v_of db c 1); commit draft);
      shows "and comes after it" (Some 12) (v_of db c 1))

(* The log tells of the change and of the way back, and whoever follows that would lose what somebody else has made of it. *)
let%test_unit "what is changed and changed back is a change, too" =
  with_docs [ doc 1 [ ("v", i 1) ] ] (fun db c ->
      index ~unique:true db c [ ("v", up) ];
      let there_and_back others =
        let draft, mine = begun db in
        put draft mine 1 10;
        ignore (Engine.insert draft mine (doc 2 [ ("v", i 20) ]));
        others ();
        check "taken away again" (Engine.remove draft mine (by_id 2) = 1);
        put draft mine 1 1;
        ignore (Engine.insert draft mine (doc 3 [ ("v", i 30) ]));
        Fun.protect (fun () -> commit draft) ~finally:(fun () -> Engine.end_draft draft; List.iter (fun n -> ignore (Engine.remove db c (by_id n))) [ 2; 3; 4 ])
      in
      let is_told what others = is_refused what 112 (fun () -> there_and_back others) in
      is_told "somebody has changed the document" (fun () -> put db c 1 5);
      put db c 1 1;
      is_told "or made one with the same _id" (fun () -> ignore (Engine.insert db c (doc 2 [ ("v", i 2) ])));
      is_told "or with the same value of a unique index" (fun () -> ignore (Engine.insert db c (doc 4 [ ("v", i 20) ])));
      there_and_back (fun () -> ignore (Engine.insert db c (doc 4 [ ("v", i 40) ])));
      check_docs "nobody was in its way" [ doc 1 [ ("v", i 1) ] ] (Engine.find db c all))

let%test_unit "collections and indexes that it makes" =
  with_docs ~log:logged [ doc 1 [] ] (fun db _ ->
      let make db name =
        let c = Engine.collection db name in
        Engine.create_collection db c ~validation:(Option.get (Validation.make (d [ ("v", d [ ("$type", s "int") ]) ]))) ();
        index ~unique:true db c [ ("v", up) ];
        index db c [ ("tags", up) ];
        c
      in
      let draft = Engine.draft db and other = Engine.draft db in
      let mine = make draft "new" in
      ignore (Engine.insert draft mine (doc 1 [ ("v", i 1); ("tags", l [ i 1; i 2 ]) ]));
      is_refused "the index holds" 11000 (fun () -> Engine.insert draft mine (doc 2 [ ("v", i 1) ]));
      Engine.end_draft draft;
      let draft = Engine.draft db in
      let mine = make draft "new" in
      List.iter (fun n -> ignore (Engine.insert draft mine (doc n [ ("v", i n); ("tags", l [ i n; i 2 ]) ]))) [ 1; 2; 3 ];
      check "nobody knows of it" (Engine.collection_opt db "new" = None);
      let hers = make other "new" in
      ignore (Engine.insert other hers (doc 9 [ ("v", i 9) ]));
      commit draft;
      let c = Option.get (Engine.collection_opt db "new") in
      check "it is the same one" (Engine.uuid c = Engine.uuid mine);
      check_ids "by its index" [ "1"; "2"; "3" ] (Engine.find db c (d [ ("tags", i 2) ]));
      check "sound" (Check.is_sound (Engine.check db c));
      is_refused "it is refused" 121 (fun () -> Engine.insert db c (doc 4 [ ("v", s "x") ]));
      is_refused "the second one that makes it" 112 (fun () -> commit other);
      check "nothing of it" (Engine.count db c all = 3);
      Engine.close db)

(* It would not come with the draft, and who does it has to know. *)
let%test_unit "what is done to a whole collection does not go with others" =
  with_docs [ doc 1 [ ("v", i 1) ] ] (fun db c ->
      index db c [ ("v", up) ];
      let hidden = d [ ("index", d [ ("name", s "v_1"); ("hidden", Bson.Bool true) ]) ] and out into = [ d [ ("$out", s into) ] ] in
      let valid = Option.get (Validation.make (d [ ("v", d [ ("$gt", i 0) ]) ])) in
      let was = (Engine.collection_names db, Engine.indexes c) in
      List.iter
        (fun (what, f) ->
          let draft, mine = begun db in
          is_refused what 263 (fun () -> f draft mine);
          Engine.end_draft draft)
        [ ("an index", fun draft c -> index draft c [ ("w", up) ]); ("without one", fun draft c -> Engine.drop_index draft c ~name:"v_1"); ("without any", fun draft c -> Engine.drop_indexes draft c);
          ("made anew", fun draft c -> Engine.rebuild_indexes draft c (fun _ -> true)); ("another option", fun draft c -> Engine.modify draft c hidden);
          ("another validation", fun draft c -> Engine.create_collection draft c ~validation:valid ()); ("another name", fun draft _ -> Engine.rename_collection draft "t" ~into:"u");
          ("a limit", fun draft c -> Engine.cap draft c ~size:10_000); ("dropped", fun draft _ -> Engine.drop_collection draft "t"); ("all of them", fun draft _ -> Engine.drop_all draft);
          ("with other documents", fun draft c -> ignore (Engine.aggregate draft c (out "t"))); ("a new one of a pipeline", fun draft c -> ignore (Engine.aggregate draft c (out "u"))) ];
      check "nothing of that is there" ((Engine.collection_names db, Engine.indexes c) = was);
      let draft, mine = begun db in
      index draft mine [ ("v", up) ];
      Engine.create_collection draft mine ();
      ignore (Engine.aggregate draft mine [ d [ ("$set", d [ ("v", i 5) ]) ]; d [ ("$merge", s "t") ] ]);
      ignore (Engine.aggregate draft mine [ d [ ("$merge", s "u") ] ]);
      commit draft;
      check "what is there already may be made, and a pipeline can merge" (Engine.indexes c = snd was && v_of db c 1 = Some 5 && v_of db (Engine.collection db "u") 1 = Some 5))

(* Its catalog says nothing of where things lie in the files now. *)
let%test_unit "it is a transaction, and has none" =
  with_docs [ doc 1 [] ] (fun db c ->
      let draft, mine = begun db in
      let is_misused what f = check_raises what (function Invalid_argument _ -> true | _ -> false) (fun () -> ignore (f ())) in
      is_misused "one" (fun () -> Engine.begin_txn draft);
      is_misused "a snapshot" (fun () -> Engine.begin_txn ~snapshot:true draft);
      is_misused "one of several databases" (fun () -> Engine.in_all [ draft ] ignore);
      is_misused "another draft" (fun () -> Engine.draft draft);
      is_misused "a note, which would be lost" (fun () -> Engine.note draft "key" (Some "value"));
      Engine.together draft (fun tx -> List.iter (fun n -> ignore (Engine.insert draft ~tx mine (doc n []))) [ 2; 3 ]);
      commit draft;
      count "a function is a part of it" 3 (Engine.count db c all))

let%test_unit "a collection that has changed is read as it was, and not written" =
  with_docs [ doc 1 [ ("v", i 1) ] ] (fun db c ->
      let after name what =
        let draft, mine = begun db in
        what ();
        count (name ^ ": it is read") 1 (Engine.count draft mine all);
        is_refused (name ^ ": it is not written") 112 (fun () -> put draft mine 1 7);
        Engine.end_draft draft;
        let draft, mine = begun db in
        put draft mine 1 1;
        Engine.end_draft draft
      in
      after "an index" (fun () -> index db c [ ("v", up) ]);
      after "its validation" (fun () -> Engine.set_validation db c (Validation.make (d [ ("v", d [ ("$gt", i 0) ]) ])));
      (* a flag of an index is not such a change *)
      let draft, mine = begun db in
      ignore (Engine.insert db c (doc 2 [ ("v", l [ i 1; i 2 ]) ]));
      put draft mine 1 5;
      commit draft;
      ignore (Engine.remove db c (by_id 2));
      after "another one" (fun () ->
          Engine.drop_collection db "t";
          ignore (Engine.insert db c (doc 1 []));
          ignore (Engine.insert db c (doc 2 [])));
      ignore (Engine.remove db c (by_id 2)))

let%test_unit "in the log it is one transaction" =
  with_db ~log:logged (fun db ->
      let c = Engine.collection db "t" in
      ignore (Engine.insert db c (doc 1 [ ("v", i 1) ]));
      let draft, mine = begun db in
      put draft mine 1 2;
      ignore (Engine.insert draft mine (doc 2 []));
      ignore (Engine.insert draft (Engine.collection draft "new") (doc 3 []));
      ignore (Engine.remove draft mine (by_id 2));
      ignore (Engine.insert db c (doc 9 []));
      let before = (Engine.oplog_last db).lsn in
      let by = d [ ("txnNumber", i 7) ] in
      Engine.commit_draft draft ~by ();
      let told (e : Oplog.entry) =
        match e.what with Inserted _ -> "insert" | Changed _ -> "change" | Replaced _ -> "replace" | Deleted -> "delete" | Measured _ -> "measured"
                          | Command c -> fst (List.hd (Bson.fields c))
      in
      let entries = tail ~after:before db in
      check_eq "what it is told" ~show:(String.concat " ") ~expected:[ "change"; "insert"; "create"; "insert"; "delete" ] ~got:(List.map told entries);
      check "in this order" (List.mapi (fun k (e : Oplog.entry) -> e.index = k && e.lsn = before + 1 + k) entries |> List.for_all Fun.id);
      check "with one time, by whom it is" (List.for_all (fun (e : Oplog.entry) -> e.time = (List.hd entries).time && e.session = Some by) entries);
      let draft, mine = begun db in
      ignore (Engine.find draft mine all);
      commit draft;
      count "one that only reads is not in there" (before + 5) (Engine.oplog_last db).lsn)

let%test_unit "who observes hears of it" =
  with_docs [ doc 1 [ ("v", i 1) ]; doc 2 [ ("v", i 1) ] ] (fun db c ->
      let heard = ref [] in
      let tell : Observer.move -> unit = function
        | Added { id; _ } -> heard := ("+" ^ id) :: !heard
        | Changed { id; _ } -> heard := ("~" ^ id) :: !heard
        | Removed { id; _ } -> heard := ("-" ^ id) :: !heard
      in
      let stop = Engine.observe db c (Backend.query ~selector:(d [ ("v", i 1) ]) ()) tell in
      heard := [];
      let draft, mine = begun db in
      ignore (Engine.insert draft mine (doc 3 [ ("v", i 1) ]));
      put draft mine 2 2;
      Eio.Fiber.yield ();
      check "nothing yet" (!heard = []);
      commit draft;
      let done_ = Eio.Promise.create () in
      Engine.fence c (fun () -> Eio.Promise.resolve (snd done_) ());
      Eio.Promise.await (fst done_);
      check_eq "both" ~show:(String.concat " ") ~expected:[ "+3"; "-2" ] ~got:(List.sort String.compare !heard);
      stop ())

let%test_unit "what has expired stays while somebody has it in hand" =
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let long_ago n = doc n [ ("at", Bson.Date 0L); ("v", i 0) ] in
      List.iter (fun n -> ignore (Engine.insert db c (long_ago n))) [ 1; 2; 3 ];
      index ~expire_after:1. db c [ ("at", up) ];
      let draft, mine = begun db in
      put draft mine 2 5;
      Engine.expire db;
      check_ids "only this one" [ "2" ] (Engine.find db c all);
      commit draft;
      shows "it is right" (Some 5) (v_of db c 2);
      Engine.expire db;
      count "and then it goes" 0 (Engine.count db c all))

let%test_unit "a database that is closed ends them" =
  eio (fun sw ->
      let dir = directory () in
      using ~sw ~dir (fun db ->
          let draft, mine = begun db in
          ignore (Engine.insert draft mine (doc 1 []));
          Engine.close db;
          check_raises "it is closed" (( = ) Store.Closed) (fun () -> Engine.insert draft mine (doc 2 []));
          check_raises "nothing is committed" (function Store.Closed | Invalid_argument _ -> true | _ -> false) (fun () -> commit draft);
          Engine.end_draft draft);
      using ~sw ~dir (fun db -> check "nothing is there" (Engine.collection_names db = [])))

(* ---- as in a model ------------------------------------------------------------------------------------------------- *)

module Model = Map.Make (Int)

type open_ = {
  draft : Engine.t;
  mine : Engine.collection;
  was : Bson.t Model.t;
  mutable own : Bson.t Model.t;
  mutable written : int list;
  mutable keys : int list;
}

let key doc = Bson.get_int doc "u"
let is_so f = Option.fold ~none:false ~some:f
let holds_key u model = Model.exists (fun _ doc -> key doc = Some u) model

(* Several of them and the database itself write into the same few documents. The model says who is refused, and what is there. *)
let%test_unit "random transactions beside one another" =
  let rounds = match Sys.getenv_opt "BURROW_ROUNDS" with Some n -> int_of_string n | None -> 6 in
  for round = 1 to rounds do
    Random.init (round * 7919);
    with_db ?log:(if round mod 2 = 0 then Some logged else None) (fun db ->
        let c = Engine.collection db "t" in
        index ~unique:true ~sparse:true db c [ ("u", up) ];
        index db c [ ("tags", up); ("v", down) ];
        index db c [ ("$**", up) ];
        let made n =
          doc n
            ([ ("v", i (Random.int 5)); ("tags", if Random.bool () then i (Random.int 9) else l (List.init (Random.int 4) (fun _ -> i (Random.int 9)))) ]
            @ (if Random.int 3 > 0 then [ ("u", i (Random.int 40)) ] else [])
            @ if Random.int 20 = 0 then [ ("long", s (String.make (Random.int 3000) 'x')) ] else [])
        in
        let file = ref Model.empty in
        let store db c n = function
          | Some doc -> ignore (change db c ~upsert:true (by_id n) doc)
          | None -> ignore (Engine.remove db c (by_id n))
        in
        let into model n = function Some doc -> Model.add n doc model | None -> Model.remove n model in
        let same_in what db c model =
          let found = Engine.find db c ~sort:(d [ ("_id", up) ]) all in
          check_eq what ~show:show_docs ~expected:(List.map snd (Model.bindings model)) ~got:found
        in
        let drafts = ref [] in
        let begin_ () = let draft, mine = begun db in drafts := { draft; mine; was = !file; own = !file; written = []; keys = [] } :: !drafts in
        let leave it = drafts := List.filter (( != ) it) !drafts; Engine.end_draft it.draft in
        let is_as_before it n = Option.equal Bson.equal (Model.find_opt n it.was) (Model.find_opt n !file) in
        let is_new_there it u = Model.exists (fun n doc -> key doc = Some u && Option.bind (Model.find_opt n it.was) key <> Some u) !file in
        (* what the database is to say to this write of this one *)
        let judged it n doc =
          let others = List.filter (( != ) it) !drafts in
          let is_there = Model.mem n it.own and there_before = Option.bind (Model.find_opt n it.own) key in
          let gains = match Option.bind doc key with Some u when there_before <> Some u -> Some u | _ -> None in
          let nothing_to_do = (doc = None && not is_there) || Option.equal Bson.equal doc (Model.find_opt n it.own) in
          if nothing_to_do then `Nothing
          else if List.exists (fun o -> List.mem n o.written) others then `Refused 112
          else if is_so (fun u -> holds_key u it.own) gains then `Refused (if is_as_before it n || List.mem n it.written then 11000 else 112)
          else if is_so (fun u -> List.exists (fun o -> List.mem u o.keys) others) gains then `Refused 112
          else if (not (List.mem n it.written)) && not (is_as_before it n) then `Refused 112
          else if is_so (fun u -> (not (List.mem u it.keys)) && is_new_there it u) gains then `Refused 112
          else `Done gains
        in
        let write it =
          let n = Random.int 30 in
          let doc = if Random.int 4 = 0 then None else Some (made n) in
          let what = Printf.sprintf "round %d: %d gets %s" round n (match doc with Some d -> Bson.to_string d | None -> "nothing") in
          match judged it n doc with
          | `Nothing -> store it.draft it.mine n doc
          | `Refused code ->
            is_refused what code (fun () -> store it.draft it.mine n doc);
            leave it
          | `Done gains ->
            store it.draft it.mine n doc;
            it.own <- into it.own n doc;
            it.written <- n :: it.written;
            it.keys <- Option.to_list gains @ it.keys
        in
        let outside () =
          let n = Random.int 30 in
          let doc = if Random.int 4 = 0 then None else Some (made n) in
          let u = Option.bind doc key in
          if is_so (fun u -> holds_key u (Model.remove n !file)) u then is_refused "outside" 11000 (fun () -> store db c n doc)
          else begin store db c n doc; file := into !file n doc end
        in
        let end_ it =
          same_in "what it sees" it.draft it.mine it.own;
          let is_other n = not (Option.equal Bson.equal (Model.find_opt n it.was) (Model.find_opt n it.own)) in
          let net = List.filter is_other (List.sort_uniq Int.compare it.written) in
          let after = List.fold_left (fun model n -> into model n (Model.find_opt n it.own)) !file net in
          let keys = List.filter_map (fun (_, doc) -> key doc) (Model.bindings after) in
          let twice = List.length (List.sort_uniq Int.compare keys) < List.length keys in
          if List.for_all (is_as_before it) net && not twice then begin commit it.draft; file := after end
          else is_refused "it comes too late" 112 (fun () -> commit it.draft);
          leave it
        in
        for _ = 1 to 300 do
          match (Random.int 12, !drafts) with
          | (0 | 1), l when List.length l < 5 -> begin_ ()
          | 2, _ -> outside ()
          | 3, (_ :: _ as l) -> end_ (List.nth l (Random.int (List.length l)))
          | _, (_ :: _ as l) -> write (List.nth l (Random.int (List.length l)))
          | _, [] -> begin_ ()
        done;
        List.iter end_ !drafts;
        same_in "at the end" db c !file;
        let found = Engine.check db c in
        check_eq "sound" ~show:(String.concat "\n") ~expected:[] ~got:(found.wrong @ List.concat_map (fun (i : Check.index) -> i.wrong) found.indexes))
  done
