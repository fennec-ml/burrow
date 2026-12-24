(* Collections with a text index, in memory and on disk. *)
open Hunt_unit
open Burrow_db

let () = Burrow_text.install ()
let of_json text = Burrow_core.Ejson.of_string text
let maybe = Option.map of_json
let query ?sort ?skip ?limit ?fields selector = Burrow_core.Backend.query ~selector:(of_json selector) ?sort:(maybe sort) ?skip ?limit ?fields:(maybe fields) ()
let show docs = String.concat ", " (List.map Bson.to_string docs)
let list text = Option.get (Bson.get_list (of_json (Printf.sprintf {|{"l": %s}|} text)) "l")
let gives what expected got = check_eq ~show what ~expected:(list expected) ~got ~equal:(List.equal Bson.same)
let refused code what f = check_raises (Printf.sprintf "%s: %d" what code) (function Query.Refused.Refused (n, _) -> n = code | _ -> false) (fun () -> ignore (f ()))

module Engine = Burrow.Engine

(* [f] may open several, by the names of their directories, and open one again *)
let with_engines f =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let dir = Filename.temp_dir "burrow" "" in
  let place = Filename.concat dir in
  Fun.protect (fun () -> f place (fun name -> Engine.open_ ~sw ~durability:No_sync (place name))) ~finally:(fun () -> ignore (Sys.command ("rm -r " ^ Filename.quote dir)))

let with_engine f = with_engines (fun _ open_ -> f (open_ "one"))

let on_disk f = with_engine (fun engine -> f (embedded engine))

(* the same in both *)
let everywhere f =
  f (in_memory ());
  on_disk f

let index ?(name = "words") ?(options = "{}") ?partial ?(unique = false) c keys =
  ensure_index c ~name ~keys:(of_json keys) ~unique ~sparse:false ?partial:(maybe partial) ~options:(Bson.fields (of_json options))

let ids docs = List.map (fun d -> Option.get (Bson.get_int d "_id")) docs
let found c ?sort ?skip ?limit selector = ids (find c (query ?sort ?skip ?limit selector))
let finds c what expected selector = check_eq what ~expected ~got:(List.sort compare (found c selector))

let mails =
  [ {|{"_id": 1, "box": 1, "subject": "Rechnung für den Kaffee", "body": "Anbei die Rechnung. Tea is cheaper."}|};
    {|{"_id": 2, "box": 1, "subject": "Tea", "body": "Two teas and a coffee", "read": true}|};
    {|{"_id": 3, "box": 2, "subject": "Coffee break", "body": "We drink tea, tea and more tea."}|};
    {|{"_id": 4, "box": 2, "subject": "Nothing", "body": "at all"}|} ]

let filled db =
  let c = collection db "mails" in
  List.iter (fun mail -> ignore (insert c (of_json mail))) mails;
  c

let%test_unit "words, phrases and what is excluded" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"subject": "text", "body": "text"}|};
      finds c "a word" [ 1; 2; 3 ] {|{"$text": {"$search": "tea"}}|};
      finds c "one of several" [ 1; 2; 3 ] {|{"$text": {"$search": "coffee rechnung"}}|};
      finds c "without another" [ 1; 3 ] {|{"$text": {"$search": "tea -two"}}|};
      finds c "a phrase" [ 3 ] {|{"$text": {"$search": "\"more tea\""}}|};
      finds c "with another condition" [ 2 ] {|{"$text": {"$search": "tea"}, "read": true}|};
      finds c "or something else" [ 2; 3; 4 ] {|{"$or": [{"$text": {"$search": "coffee"}}, {"_id": 4}]}|};
      finds c "nothing" [] {|{"$text": {"$search": "beer"}}|};
      check_eq "counted" ~expected:3 ~got:(count c (of_json {|{"$text": {"$search": "tea"}}|})))

let%test_unit "the best first" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"subject": "text", "body": "text"}|} ~options:{|{"weights": {"subject": 10}}|};
      let score = {|{"s": {"$meta": "textScore"}}|} in
      check_eq "in order" ~expected:[ 2; 3; 1 ] ~got:(found c ~sort:score {|{"$text": {"$search": "tea"}}|});
      check_eq "a page" ~expected:[ 3 ] ~got:(found c ~sort:score ~skip:1 ~limit:1 {|{"$text": {"$search": "tea"}}|});
      gives "with their score" {|[{"_id": 2, "s": 11.666666666666666}, {"_id": 3, "s": 1.53125}, {"_id": 1, "s": 0.6}]|}
        (find c (query ~sort:score ~fields:{|{"s": {"$meta": "textScore"}, "_id": 1}|} {|{"$text": {"$search": "tea"}}|})))

let%test_unit "fields before the texts" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"box": 1, "subject": "text", "body": "text"}|};
      finds c "in one box" [ 1; 2 ] {|{"box": 1, "$text": {"$search": "tea"}}|};
      finds c "in the other" [ 3 ] {|{"box": {"$in": [2]}, "$text": {"$search": "tea"}}|};
      finds c "in none" [] {|{"box": 3, "$text": {"$search": "tea"}}|};
      refused 291 "in any" (fun () -> find c (query {|{"$text": {"$search": "tea"}}|}));
      refused 201 "in several" (fun () -> insert c (of_json {|{"_id": 5, "box": [1, 2], "subject": "tea"}|})))

let%test_unit "no two documents have a term with the same score where it is unique" =
  everywhere (fun db ->
      let c = collection db "unique" in
      let insert text = insert c (of_json text) in
      index c {|{"box": 1, "a": "text"}|} ~unique:true;
      ignore (insert {|{"_id": 1, "box": 1, "a": "green tea"}|});
      ignore (insert {|{"_id": 2, "box": 1, "a": "tea"}|});
      ignore (insert {|{"_id": 3, "box": 2, "a": "tea"}|});
      let told = {|E11000 duplicate key error index: words dup key: { box: 1, _fts: "tea", _ftsx: 1.1 }|} in
      let is_told = function Query.Refused.Refused (11000, why) -> why = told || (prerr_endline why; false) | _ -> false in
      check_raises "a duplicate" is_told (fun () -> ignore (insert {|{"_id": 4, "box": 1, "a": "TEA"}|}));
      finds c "it is not there" [ 1; 2 ] {|{"box": 1, "$text": {"$search": "tea"}}|})

let%test_unit "documents change" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"subject": "text", "body": "text"}|};
      let change selector what = ignore (update c ~multi:true ~upsert:false (of_json selector) (of_json what)) in
      change {|{"_id": 4}|} {|{"$set": {"body": "tea at last"}}|};
      change {|{"_id": 1}|} {|{"$unset": {"body": 1}}|};
      finds c "with their new texts" [ 2; 3; 4 ] {|{"$text": {"$search": "tea"}}|};
      change {|{"$text": {"$search": "tea"}}|} {|{"$set": {"subject": "Water", "body": "water"}}|};
      finds c "not with the old ones" [] {|{"$text": {"$search": "tea"}}|};
      check_eq "removed" ~expected:3 ~got:(remove c (of_json {|{"$text": {"$search": "water"}}|}));
      finds c "nor when they are gone" [] {|{"$text": {"$search": "water"}}|};
      finds c "the others are there" [ 1 ] {|{"$text": {"$search": "kaffee"}}|})

let%test_unit "each of many is changed once, though it has another place in the index then" =
  everywhere (fun db ->
      let c = collection db "many" and tea = of_json {|{"$text": {"$search": "tea"}}|} in
      index c {|{"a": "text"}|};
      transaction (fun () -> for n = 1 to 1000 do ignore (insert c (of_json (Printf.sprintf {|{"_id": %d, "a": "green tea", "n": 0}|} n))) done);
      check_eq "changed" ~expected:1000 ~got:(update c ~multi:true ~upsert:false tea (of_json {|{"$inc": {"n": 1}, "$set": {"a": "black tea"}}|}));
      check_eq "once" ~expected:1000 ~got:(count c (of_json {|{"$text": {"$search": "black"}, "n": 1}|}));
      check_eq "removed" ~expected:1000 ~got:(remove c tea);
      check_eq "nothing is left" ~expected:0 ~got:(count c (of_json {|{"$text": {"$search": "tea"}}|})))

(* which could tell all but the words *)
let%test_unit "beside an index of columns" =
  on_disk (fun db ->
      let c = collection db "many" in
      transaction (fun () ->
          for n = 1 to 1200 do ignore (insert c (of_json (Printf.sprintf {|{"_id": %d, "a": "%s tea", "n": %d}|} n (if n mod 2 = 0 then "green" else "black") (n mod 3)))) done);
      index c {|{"a": "text"}|};
      index c ~name:"columns" ~options:{|{"wildcardProjection": {"n": 1, "a": 1}}|} {|{"$**": "columnstore"}|};
      let asked = {|{"$text": {"$search": "green"}, "n": 1}|} in
      check_eq "counted" ~expected:200 ~got:(count c (of_json asked));
      let first sort = found c ~sort ~limit:3 {|{"$text": {"$search": "green"}}|} in
      check_eq "in an order that they have" ~expected:[ 2; 8; 14 ] ~got:(first {|{"n": -1, "_id": 1}|});
      check_eq "in one that only the words know" ~expected:[ 1200; 1198; 1196 ] ~got:(first {|{"s": {"$meta": "textScore"}, "_id": -1}|});
      gives "in groups" {|[{"_id": 1, "all": 200}]|}
        (aggregate c [ of_json (Printf.sprintf {|{"$match": %s}|} asked); of_json {|{"$group": {"_id": "$n", "all": {"$sum": 1}}}|} ]))

let%test_unit "what a transaction writes" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"subject": "text", "body": "text"}|};
      let exception Undone in
      let tea = {|{"$text": {"$search": "tea"}}|} in
      (try
         transaction (fun () ->
             ignore (insert c (of_json {|{"_id": 5, "subject": "tea"}|}));
             ignore (remove c (of_json {|{"_id": 1}|}));
             finds c "it finds itself" [ 2; 3; 5 ] tea;
             raise Undone)
       with Undone -> ());
      finds c "and is gone if it fails" [ 1; 2; 3 ] tea;
      transaction (fun () -> ignore (insert c (of_json {|{"_id": 5, "subject": "tea"}|})));
      finds c "or there" [ 1; 2; 3; 5 ] tea)

let%test_unit "what it takes to find them is told in a transaction, too" =
  with_engine (fun engine ->
      index (filled (embedded engine)) {|{"subject": "text", "body": "text"}|};
      let took tx =
        let effort = Burrow.Effort.make () in
        ignore (Engine.find engine ?tx ~effort (Engine.collection engine "mails") (of_json {|{"$text": {"$search": "tea"}}|}));
        (Burrow.Effort.keys effort, Burrow.Effort.documents effort)
      in
      let tx = Engine.begin_txn engine in
      let show (keys, documents) = Printf.sprintf "%d keys, %d documents" keys documents in
      check_eq "as at rest" ~show ~expected:(took None) ~got:(took (Some tx));
      check "which is something" (took (Some tx) > (0, 0));
      Engine.abort_txn engine tx)

let%test_unit "pipelines" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"subject": "text", "body": "text"}|};
      let run stages = aggregate c (List.map of_json stages) in
      gives "grouped" {|[{"_id": 1, "n": 2}, {"_id": 2, "n": 1}]|}
        (run [ {|{"$match": {"$text": {"$search": "tea"}}}|}; {|{"$group": {"_id": "$box", "n": {"$sum": 1}}}|}; {|{"$sort": {"_id": 1}}|} ]);
      gives "counted" {|[{"n": 3}]|} (run [ {|{"$match": {"$text": {"$search": "tea"}}}|}; {|{"$count": "n"}|} ]);
      gives "by score" {|[{"_id": 2, "s": 1.7666666666666666}, {"_id": 3, "s": 1.53125}, {"_id": 1, "s": 0.6}]|}
        (run [ {|{"$match": {"$text": {"$search": "tea"}}}|}; {|{"$sort": {"s": {"$meta": "textScore"}}}|}; {|{"$project": {"s": 1, "t": {"$meta": "textScore"}}}|};
               {|{"$project": {"s": "$t"}}|} ]))

let%test_unit "each finds others by their words" =
  everywhere (fun db ->
      let c = filled db in
      index c {|{"subject": "text", "body": "text"}|};
      index ~name:"box" c {|{"box": 1}|};
      let join = {|{"$lookup": {"from": "mails", "let": {"box": "$box"}, "as": "found", "pipeline": [
        {"$match": {"$text": {"$search": "tea"}, "$expr": {"$eq": ["$box", "$$box"]}}}, {"$sort": {"_id": 1}}, {"$project": {"_id": 1}}]}}|} in
      let unsorted = {|{"$lookup": {"from": "mails", "let": {"box": "$box"}, "as": "found", "pipeline": [
        {"$match": {"$text": {"$search": "rechnung"}, "$expr": {"$eq": ["$box", "$$box"]}}}, {"$project": {"_id": 1}}]}}|} in
      let show = {|{"$project": {"found": 1}}|} in
      gives "in their box" {|[{"_id": 1, "found": [{"_id": 1}, {"_id": 2}]}, {"_id": 2, "found": [{"_id": 1}, {"_id": 2}]}, {"_id": 3, "found": [{"_id": 3}]}, {"_id": 4, "found": [{"_id": 3}]}]|}
        (aggregate c (List.map of_json [ join; show ]));
      gives "one of them" {|[{"_id": 1, "found": [{"_id": 1}]}, {"_id": 2, "found": [{"_id": 1}]}, {"_id": 3, "found": []}, {"_id": 4, "found": []}]|}
        (aggregate c (List.map of_json [ unsorted; show ])))

let%test_unit "no group has a score, but one can be asked for" =
  everywhere (fun db ->
      let c = collection db "words" in
      let words k = if k mod 4 = 0 then "tea tea" else "tea" in
      for k = 0 to 59 do ignore (insert c (of_json (Printf.sprintf {|{"a": %d, "w": "%s"}|} (k mod 30) (words k)))) done;
      index c {|{"w": "text"}|};
      let first = [ {|{"$match": {"$text": {"$search": "tea"}}}|}; {|{"$group": {"_id": "$a", "n": {"$sum": 1}}}|} ] in
      let groups behind = aggregate c (List.map of_json (first @ behind)) in
      let expected = "[" ^ String.concat ", " (List.init 30 (Printf.sprintf {|{"_id": %d, "n": 2}|})) ^ "]" in
      gives "none comes before another" expected (groups [ {|{"$sort": {"s": {"$meta": "textScore"}, "_id": 1}}|} ]);
      gives "nor has one" expected (groups [ {|{"$sort": {"_id": 1}}|}; {|{"$set": {"s": {"$meta": "textScore"}}}|} ]))

(* ---- live queries ---------------------------------------------------------------------------------------------------- *)

let%test_unit "a live query shows what is found, whatever is written" =
  everywhere (fun db ->
      let c = collection db "live" and random = Random.State.make [| 5 |] in
      let any n = Random.State.int random n in
      let words = [| "tea"; "teas"; "green"; "coffee"; "Kaffee"; "break" |] in
      let text () = Bson.str (String.concat " " (List.init (any 6) (fun _ -> words.(any (Array.length words))))) in
      let index_texts ~weight = index c {|{"a": "text", "b": "text"}|} ~options:(Printf.sprintf {|{"weights": {"a": %d}}|} weight) in
      index_texts ~weight:3;
      ensure_index c ~name:"n" ~keys:(of_json {|{"n": 1}|}) ~unique:false ~sparse:false;
      let score = {|{"s": {"$meta": "textScore"}}|} in
      let queries =
        [ query {|{"$text": {"$search": "tea"}}|}; query {|{"$text": {"$search": "tea -coffee"}, "n": {"$gt": 3}}|};
          query {|{"$text": {"$search": "\"green tea\""}}|} ~fields:{|{"b": 0}|}; query {|{"$text": {"$search": "tea break"}}|} ~fields:score;
          query {|{"$text": {"$search": "tea break"}}|} ~sort:{|{"s": {"$meta": "textScore"}, "_id": 1}|} ~limit:3;
          query {|{"$text": {"$search": "green"}}|} ~sort:{|{"n": 1, "_id": 1}|} ~skip:1 ~limit:2;
          query {|{"$or": [{"$text": {"$search": "kaffee"}}, {"n": 2}]}|} ]
      in
      let view q =
        let seen = Hashtbl.create 16 in
        let put doc = Hashtbl.replace seen (Query.Diff.doc_id doc) doc in
        (q, seen, observe c q ~added:put ~changed:(fun now _ -> put now) ~removed:(fun doc -> Hashtbl.remove seen (Query.Diff.doc_id doc)))
      in
      let views = List.map view queries in
      let in_order docs = List.sort Bson.compare docs in
      let write () =
        let id = Bson.(doc [ ("_id", int (any 20)) ]) in
        match any 5 with
        | 0 -> ignore (remove c id)
        | 1 -> ignore (update c ~multi:true ~upsert:false (of_json {|{"$text": {"$search": "coffee"}}|}) (of_json {|{"$inc": {"n": 1}}|}))
        | _ -> ignore (update c ~multi:false ~upsert:true id Bson.(doc [ ("$set", doc [ ("a", text ()); ("b", text ()); ("n", int (any 8)) ]) ]))
      in
      for round = 1 to 200 do
        if round mod 40 = 0 then begin drop_index c ~name:"words"; index_texts ~weight:(round / 40) end;
        if any 3 = 0 then transaction (fun () -> for _ = 0 to any 4 do write () done) else write ();
        (* one that each of them hears of *)
        ignore (insert c Bson.(doc [ ("_id", int (100 + round)); ("a", text ()); ("n", int (any 8)) ]));
        let shows_it (q, seen, _) =
          check_eq ~show (Printf.sprintf "round %d" round) ~expected:(in_order (find c q)) ~got:(in_order (List.of_seq (Hashtbl.to_seq_values seen)))
        in
        List.iter shows_it views
      done;
      List.iter (fun (_, _, (live : Burrow_core.Backend.handle)) -> live.stop ()) views)

let%test_unit "a document that changes is asked itself, and all are found again only by another index" =
  let open Burrow_core in
  let words options = (Query.Key.spec ~name:"words" (of_json {|{"a": "text"}|}) ~options:(Bson.fields (of_json options))).text in
  let now = ref (words "{}") and reads = ref 0 and live = Live.create () and shown = Hashtbl.create 8 in
  let doc id a = Bson.(doc [ ("_id", int id); ("a", str a) ]) in
  let read _ () = incr reads; (0, Seq.return (Observer.nowhere, doc 1 "green tea")) in
  let tell = Observer.by_fields ~added:(fun id _ -> Hashtbl.replace shown id ()) ~changed:(fun _ _ _ -> ()) ~removed:(Hashtbl.remove shown) in
  let stop = Live.observe live ~text:(fun () -> !now) ~read (query {|{"$text": {"$search": "tea"}}|}) tell in
  let writes at id text = Fanout.publish (Live.fan live) (Written (at, [ Live.written ~after:(doc id text) () ])) in
  let sees what ids ~read =
    check_eq what ~expected:ids ~got:(List.sort compare (List.of_seq (Hashtbl.to_seq_keys shown)));
    check_eq "read" ~expected:read ~got:!reads
  in
  sees "what is there" [ "1" ] ~read:1;
  writes 1 2 "two teas";
  writes 2 3 "coffee";
  sees "one more" [ "1"; "2" ] ~read:1;
  now := None;
  writes 3 4 "tea without an index";
  sees "and another" [ "1"; "2"; "4" ] ~read:1;
  now := words {|{"weights": {"a": 2}}|};
  writes 0 5 "coffee";
  sees "what another index has" [ "1" ] ~read:2;
  stop ()

(* ---- made for documents that are there ------------------------------------------------------------------------------- *)

let words = Array.init 3000 (fun n -> Printf.sprintf "w%dx%d" (n * 7919 mod 3000) n)
let some_text n = String.concat " " (List.init 250 (fun k -> words.(((n * 31) + (k * k * (n mod 97))) mod Array.length words)))

let%test_unit "made while others write" =
  let text n = Bson.(doc [ ("_id", int n); ("box", int (n mod 3)); ("a", str (some_text n ^ if n mod 2 = 0 then " tea" else " coffee")) ]) in
  let made keys =
    with_engine (fun engine ->
        let c = Engine.collection engine "t" and many = 4500 in
        ignore (Engine.insert_many engine c (List.init many text));
        let is_made = ref false and written = ref 0 in
        let id n = Bson.(doc [ ("_id", int n) ]) in
        Eio.Fiber.both
          (fun () ->
            Engine.ensure_index engine c ~name:"words" ~keys:(of_json keys) ~unique:false ~sparse:false;
            is_made := true)
          (fun () ->
            while not !is_made do
              let k = !written in
              incr written;
              ignore (Engine.insert engine c (text (many + k)));
              ignore (Engine.update engine c ~multi:false ~upsert:false (id (many - 1 - k)) (of_json {|{"$set": {"a": "only water"}}|}));
              ignore (Engine.remove engine c (id (7 * k)));
              (* as if nothing had been *)
              let tx = Engine.begin_txn engine in
              ignore (Engine.update engine ~tx c ~multi:false ~upsert:false (id (many / 2 - k)) (of_json {|{"$set": {"a": "only wine"}}|}));
              Engine.abort_txn engine tx;
              for _ = 1 to 5 do Eio.Fiber.yield () done
            done);
        check "several came in between" (!written > 1);
        check "it has the words of all" (Burrow.Check.is_sound (Engine.check engine c)))
  in
  made {|{"a": "text"}|};
  made {|{"box": 1, "a": "text"}|}

let%test_unit "made for documents that are there" =
  everywhere (fun db ->
      let c = filled db and tea = {|{"$text": {"$search": "tea"}}|} in
      let drop () = drop_index c ~name:"words" in
      transaction (fun () ->
          ignore (insert c (of_json {|{"_id": 5, "subject": "tea"}|}));
          index c {|{"subject": "text"}|};
          finds c "in a transaction" [ 2; 5 ] tea);
      drop ();
      index c {|{"subject": "text", "body": "text"}|} ~partial:{|{"box": 1}|};
      finds c "for some of them" [ 1; 2 ] {|{"box": 1, "$text": {"$search": "tea"}}|};
      drop ();
      refused 11000 "two with the same score" (fun () -> ignore (insert c (of_json {|{"_id": 6, "subject": "tea"}|})); index c {|{"subject": "text"}|} ~unique:true);
      ignore (insert c (of_json {|{"_id": 7, "language": "klingon", "subject": "tea"}|}));
      refused 17262 "a language that nobody knows" (fun () -> index c {|{"subject": "text"}|});
      ignore (remove c (of_json {|{"_id": {"$gte": 6}}|}));
      index c {|{"subject": "text"}|};
      finds c "after all" [ 2; 5 ] tea)

(* ---- another process, which is this program once more and does nothing else *)

let texts = {|{"subject": "text", "body": "text"}|}

let change engine what =
  let mails = Engine.collection engine "mails" and c = collection (embedded engine) "mails" in
  let drop () = Engine.drop_index engine mails ~name:"words" in
  match what with
  | "other fields" -> drop (); index c {|{"subject": "text"}|}
  | "the same again" -> drop (); index c texts
  | "rebuilt" -> Engine.rebuild_indexes engine mails (Fun.const true)
  | _ -> index c ~name:"box" {|{"box": 1}|}

let () =
  match String.split_on_char ':' (Option.value ~default:"" (Sys.getenv_opt "BURROW_CHANGE")) with
  | [ dir; what ] -> Eio_main.run (fun _ -> Eio.Switch.run (fun sw -> change (Engine.open_ ~sw ~durability:No_sync dir) what)); exit 0
  | _ -> ()

let elsewhere dir what =
  let env = Array.append (Unix.environment ()) [| Printf.sprintf "BURROW_CHANGE=%s:%s" dir what |] in
  let rec ended pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> ended pid in
  let run () = ended (Unix.create_process_env Sys.executable_name [| Sys.executable_name |] env Unix.stdin Unix.stdout Unix.stderr) in
  check_eq "it ended well" ~expected:(Unix.WEXITED 0) ~got:(Eio_unix.run_in_systhread run)

(* the texts of a document have another number in each index that is made of them *)
let%test_unit "a cursor ends with the index that it reads, whoever makes it anew" =
  let after what ~is_here =
    with_engines (fun place open_ ->
        let engine = open_ "one" in
        index (filled (embedded engine)) texts;
        let cursor = Engine.cursor engine (Engine.collection engine "mails") (of_json {|{"$text": {"$search": "tea"}}|}) in
        let first = Engine.next cursor 1 in
        if is_here then change engine what else elsewhere (place "one") what;
        first @ Engine.next cursor 10)
  in
  List.iter
    (fun is_here ->
      List.iter (fun what -> refused 175 what (fun () -> after what ~is_here)) [ "other fields"; "the same again"; "rebuilt" ];
      check_eq "nothing is wrong with another index" ~expected:[ 1; 2; 3 ] ~got:(List.sort compare (ids (after "another" ~is_here))))
    [ true; false ]

let%test_unit "a copy of one moment, and another that follows the log from the start" =
  with_engines (fun place open_ ->
      let engine = open_ "one" in
      Engine.keep_log engine (Some Burrow.Oplog.usual);
      let db = embedded engine in
      let c = filled db in
      index c {|{"box": 1, "subject": "text", "body": "text"}|} ~options:{|{"weights": {"subject": 10}, "default_language": "german"}|} ~partial:{|{"box": {"$lt": 9}}|};
      Engine.backup engine (place "copy");
      ignore (insert c (of_json {|{"_id": 5, "box": 1, "subject": "Tea", "body": "und Rechnungen"}|}));
      ignore (update c ~multi:true ~upsert:false (of_json {|{"box": 2}|}) (of_json {|{"$set": {"subject": "Tee und tea"}}|}));
      ignore (remove c (of_json {|{"_id": 1}|}));
      let entries = match Engine.oplog_read engine ~after:0 max_int with Some (entries, _) -> entries | None -> fail "the log begins later" in
      let same name =
        let other = open_ name in
        let of_ engine = collection (embedded engine) "mails" and there = Engine.collection other "mails" in
        Engine.oplog_apply other entries;
        let score = {|{"s": {"$meta": "textScore"}}|} in
        let answer engine box =
          find (of_ engine) (query (Printf.sprintf {|{"box": %d, "$text": {"$search": "tea rechnung"}}|} box) ~sort:score ~fields:score)
        in
        List.iter (fun box -> check_eq name ~show ~expected:(answer engine box) ~got:(answer other box)) [ 1; 2 ];
        let described c = List.map (fun index -> Bson.Document (Query.Key.description index)) (Engine.indexes c) in
        check_eq (name ^ ": its index") ~show ~expected:(described (Engine.collection engine "mails")) ~got:(described there);
        check (name ^ ": sound") (Burrow.Check.is_sound (Engine.check other there))
      in
      same "copy";
      same "follower")

let%test_unit "without an index" =
  everywhere (fun db ->
      let c = filled db in
      let tea = {|{"$text": {"$search": "tea"}}|} in
      refused 27 "find" (fun () -> find c (query tea));
      refused 27 "count" (fun () -> count c (of_json tea));
      refused 27 "remove" (fun () -> remove c (of_json tea));
      refused 27 "a collection that is not there" (fun () -> find (collection db "nope") (query tea)))

let%test_unit "in a transaction beside others" =
  with_engine (fun db ->
      let c = Engine.collection db "mails" in
      List.iter (fun mail -> ignore (Engine.insert db c (of_json mail))) mails;
      Engine.ensure_index db c ~name:"words" ~keys:(of_json {|{"subject": "text", "body": "text"}|}) ~unique:false ~sparse:false;
      let draft = Engine.draft db in
      let mine = Engine.collection draft "mails" in
      let found db c word = List.sort compare (ids (Engine.find db c (of_json (Printf.sprintf {|{"$text": {"$search": "%s"}}|} word)))) in
      ignore (Engine.update draft mine ~multi:false ~upsert:false (of_json {|{"_id": 4}|}) (of_json {|{"$set": {"body": "biscuits"}}|}));
      ignore (Engine.insert draft mine (of_json {|{"_id": 5, "subject": "More biscuits"}|}));
      ignore (Engine.remove draft mine (of_json {|{"_id": 2}|}));
      ignore (Engine.insert db c (of_json {|{"_id": 6, "body": "biscuits for all"}|}));
      check "in it" (found draft mine "biscuits" = [ 4; 5 ] && found draft mine "tea" = [ 1; 3 ]);
      check "outside" (found db c "biscuits" = [ 6 ] && found db c "tea" = [ 1; 2; 3 ]);
      Engine.commit_draft draft ();
      check "at the end" (found db c "biscuits" = [ 4; 5; 6 ] && found db c "tea" = [ 1; 3 ] && Burrow.Check.is_sound (Engine.check db c)))

(* The first of them waits until nobody else writes into [a], and the others are written together then. *)
let%test_unit "nobody finds the words of a transaction that was refused beside others" =
  with_engines (fun _ open_ ->
      let a = open_ "a" and b = open_ "b" in
      let mail n word = of_json (Printf.sprintf {|{"_id": %d, "body": "%s"}|} n word) in
      let add db n word = ignore (Engine.insert db (Engine.collection db "mails") (mail n word)) in
      let index db = Engine.ensure_index db (Engine.collection db "mails") ~name:"words" ~keys:(of_json {|{"body": "text"}|}) ~unique:false ~sparse:false in
      List.iter (fun db -> add db 0 "water"; index db) [ a; b ];
      let begun ?late n into =
        let drafts = List.map (fun db -> Engine.draft db) into in
        List.iter (fun draft -> add draft n "tea") drafts;
        Option.iter (fun db -> add db n "coffee") late;
        fun () -> match Engine.commit_drafts drafts () with () -> true | exception Query.Refused.Refused (112, _) -> false
      in
      let commits = [ begun 1 [ a; b ]; begun 2 [ a; b ] ~late:b; begun 3 [ a; b ] ~late:a; begun 4 [ b; a ] ] in
      let tx = Engine.begin_txn a in
      let then_go_on () = for _ = 1 to 5 do Eio.Fiber.yield () done; Engine.abort_txn a tx in
      let went, () = Eio.Fiber.pair (fun () -> Eio.Fiber.List.map (fun commit -> commit ()) commits) then_go_on in
      check "two were refused, one after it had written into the other database" (went = [ true; false; false; true ]);
      let found word db =
        let asked = of_json (Printf.sprintf {|{"$text": {"$search": "%s"}}|} word) in
        List.sort compare (ids (Engine.find db (Engine.collection db "mails") asked))
      in
      check "their words are not there" (List.map (found "tea") [ a; b ] = [ [ 1; 4 ]; [ 1; 4 ] ]);
      check "but those of who was faster" (List.map (found "coffee") [ a; b ] = [ [ 3 ]; [ 2 ] ]);
      check "and all is sound" (List.for_all (fun db -> Burrow.Check.is_sound (Engine.check db (Engine.collection db "mails"))) [ a; b ]))

(* as a program is that does not call [Burrow_text.install] *)
let without_library f =
  let library = Query.Text_index.library in
  let there = !library in
  library := None;
  Fun.protect f ~finally:(fun () -> library := there)

let%test_unit "what a program without the library does with a file that has such an index" =
  let tea = {|{"$text": {"$search": "tea"}}|} in
  with_engines (fun _ open_ ->
      let opened f =
        let engine = open_ "one" in
        Fun.protect (fun () -> let db = embedded engine in f engine db (collection db "mails")) ~finally:(fun () -> Engine.close engine)
      in
      opened (fun _ db c -> ignore (filled db); index c {|{"subject": "text", "body": "text"}|} ~partial:{|{"box": {"$lt": 9}}|});
      without_library (fun () ->
          opened (fun engine _ c ->
              refused 67 "find" (fun () -> find c (query tea));
              refused 67 "count" (fun () -> count c (of_json tea));
              finds c "another way" [ 1; 2 ] {|{"box": 1}|};
              refused 67 "insert" (fun () -> insert c (of_json {|{"_id": 5, "box": 1}|}));
              refused 67 "update" (fun () -> update c ~multi:false ~upsert:false (of_json {|{"_id": 1}|}) (of_json {|{"$set": {"read": true}}|}));
              refused 67 "remove" (fun () -> remove c (of_json {|{"_id": 1}|}));
              refused 67 "another one" (fun () -> index c ~name:"others" {|{"body": "text"}|});
              refused 67 "check" (fun () -> Engine.check engine (Engine.collection engine "mails"));
              ignore (insert c (of_json {|{"_id": 9, "box": 9, "subject": "tea"}|}));
              check_eq "one of which the index knows nothing" ~expected:1 ~got:(remove c (of_json {|{"_id": 9}|}))));
      opened (fun engine _ c ->
          finds c "all as it was" [ 1; 2; 3 ] {|{"box": {"$lt": 9}, "$text": {"$search": "tea"}}|};
          check_eq "whole" ~expected:true ~got:(Burrow.Check.is_sound (Engine.check engine (Engine.collection engine "mails"))));
      without_library (fun () ->
          opened (fun engine _ c ->
              Engine.drop_index engine (Engine.collection engine "mails") ~name:"words";
              check_eq "as long as it is there" ~expected:1 ~got:(remove c (of_json {|{"_id": 1}|})))))
