(* Memory runs out, at each place where the C asks for some: at one of them, and at all from there on. Whatever was asked for is then refused
   with Out_of_memory or done all the same, others are none the worse, and nothing is lost or done by halves. *)
include Hunt_unit

let i = Bson.int
let s = Bson.str
let l = Bson.array
let d = Bson.doc

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let with_directory f =
  let dir = Filename.temp_dir "burrow-scarce" "" in
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)

(* Each time one place later, until there was memory for all of it. [sound] has all the memory that there is, and [f] until it says that it begins. *)
let each_from what f ~sound =
  let rec go and_later n =
    let result = match f ~begins:(fun () -> Scarce.after n and_later) with v -> Ok v | exception Out_of_memory -> Error Out_of_memory | exception e -> Error e in
    let missing = Scarce.enough () in
    let told = Printf.sprintf "%s, without memory %s after %d times" what (if and_later then "for good" else "once") n in
    (match result with
    | Ok _ | Error Out_of_memory -> ()
    | Error e -> fail (told ^ ": " ^ Printexc.to_string e));
    (try sound result with e -> fail (told ^ ", and then: " ^ Printexc.to_string e));
    if missing > 0 then go and_later (n + 1 + (n / 20))
  in
  go false 0;
  go true 0

let each what f = each_from what (fun ~begins -> begins (); f ())

type within = { within : 'a. ?durability:Store.durability -> string -> (Engine.t -> Engine.collection -> 'a) -> 'a }

let document n =
  let place = l [ Bson.float (float_of_int (n mod 90)); Bson.float (float_of_int (n mod 45)) ] in
  d [ ("_id", i n); ("n", i (n * 7919 mod 1000)); ("g", i (n mod 30)); ("t", s (Printf.sprintf "text number %d of many words" n)); ("m", l [ i (n mod 10); i (n mod 13) ]); ("at", place) ]

let index db ?options c name keys = Engine.ensure_index db c ~name ~keys:(d keys) ~unique:false ~sparse:false ?options

(* one of columns, in which hardly anything is only noted *)
let with_columns db c f =
  let some = !Catalog.some_notes in
  Catalog.some_notes := 0;
  Fun.protect ~finally:(fun () -> Catalog.some_notes := some) (fun () ->
      index db c "columns" [ ("$**", s "columnstore") ] ~options:[ ("wildcardProjection", d [ ("n", i 1); ("g", i 1); ("t", i 1) ]) ];
      f ())

(* f db c, where the collection c has three hundred documents and an index of each kind *)
let with_documents f =
  Burrow_text.install ();
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  with_directory (fun dir ->
      let db = Engine.open_ ~sw ~durability:No_sync dir in
      Engine.keep_log db (Some Oplog.usual);
      let c = Engine.collection db "c" in
      List.iter (Result.iter_error raise) (Engine.insert_many db c (List.init 300 document));
      List.iter (fun (name, keys) -> index db c name keys) [ ("n", [ ("n", i 1) ]); ("m", [ ("m", i 1); ("g", i 1) ]); ("t", [ ("t", s "text") ]); ("at", [ ("at", s "2dsphere") ]) ];
      f db c;
      Engine.close db;
      ignore (Whole.check ~logged:true dir))

let one id = d [ ("_id", i id) ]

(* another one goes in, and out again *)
let goes_on db c =
  ignore (Engine.insert db c (document 9999));
  if Engine.count db c (one 9999) <> 1 then failwith "a document is not there";
  if Engine.remove db c (one 9999) <> 1 then failwith "it cannot be removed"

let%test_unit "a read is refused, and the next one has its answer" =
  with_documents (fun db c ->
      let reads what f =
        let expected = f () in
        each what f ~sound:(fun result ->
            if Result.is_ok result && result <> Ok expected then failwith "another answer";
            if f () <> expected then failwith "another answer after it";
            goes_on db c)
      in
      let finds what ?sort ?skip ?limit ?fields q =
        reads what (fun () -> Engine.find db c ?sort:(Option.map d sort) ?skip ?limit ?fields:(Option.map d fields) (d q))
      in
      let stages what l = reads what (fun () -> Engine.aggregate db c (List.map (fun stage -> d [ stage ]) l)) in
      let centre = d [ ("$centerSphere", l [ l [ i 10; i 10 ]; Bson.float 0.3 ]) ] in
      finds "by an index" [ ("n", d [ ("$lt", i 300) ]) ];
      ignore (Engine.insert db c (d [ ("_id", i 5000); ("g", i 1); ("long", s (String.make 10_000 'l')) ]));
      finds "some fields of a large document" ~fields:[ ("long", i 0) ] [ ("_id", i 5000) ];
      ignore (Engine.remove db c (one 5000));
      finds "by values in arrays" [ ("m", d [ ("$in", l [ i 1; i 5; i 12 ]) ]) ];
      finds "by none" [ ("g", i 5); ("x", Bson.Null) ];
      finds "in order" ~sort:[ ("g", i 1); ("t", i (-1)) ] [];
      finds "the first ones" ~sort:[ ("g", i 1) ] ~skip:10 ~limit:20 [];
      finds "by two indexes" [ ("$or", l [ d [ ("n", i 5) ]; d [ ("m", i 7) ] ]) ];
      finds "near" ~limit:100 [ ("at", d [ ("$nearSphere", l [ i 10; i 10 ]) ]) ];
      finds "within" [ ("at", d [ ("$geoWithin", centre) ]) ];
      finds "by words" [ ("$text", d [ ("$search", s "\"text number 17\" words") ]) ];
      reads "a count" (fun () -> [ d [ ("n", i (Engine.count db c (d [ ("m", d [ ("$gt", i 5) ]) ]))) ] ]);
      reads "the values of an index" (fun () -> [ l (Engine.distinct db c "n" (d [])) ]);
      reads "the values of documents" (fun () -> [ l (Engine.distinct db c "t" (d [])) ]);
      stages "groups" [ ("$group", d [ ("_id", s "$t"); ("n", d [ ("$sum", s "$n") ]); ("all", d [ ("$push", s "$g") ]) ]); ("$sort", d [ ("_id", i 1) ]) ];
      stages "groups by an index" [ ("$group", d [ ("_id", s "$n") ]); ("$sort", d [ ("_id", i 1) ]) ];
      stages "a join" [ ("$match", d [ ("g", i 3) ]); ("$lookup", d [ ("from", s "c"); ("localField", s "n"); ("foreignField", s "n"); ("as", s "o") ]) ];
      with_columns db c (fun () -> stages "groups by columns" [ ("$group", d [ ("_id", s "$g"); ("n", d [ ("$sum", s "$n") ]) ]); ("$sort", d [ ("_id", i 1) ]) ]);
      reads "a check" (fun () -> List.map (fun _ -> Bson.Null) (Engine.check db c).wrong);
      reads "a copy" (fun () -> with_directory (fun dir -> Engine.backup db ~compact:true (Filename.concat dir "copy"); [])))

let%test_unit "a write is done, or nothing of it" =
  with_documents (fun db c ->
      with_columns db c @@ fun () ->
      let next = ref 1000 in
      let writes what added f =
        let before = ref (Engine.count db c (d [])) in
        let run () = next := !next + 100; f !next in
        each what run ~sound:(fun result ->
            let now = Engine.count db c (d []) in
            if now <> !before + if Result.is_ok result then added else 0 then failwith (Printf.sprintf "%d documents, and then %d" !before now);
            before := now;
            goes_on db c;
            (* of an index that could not be made nothing may be left, or it goes a moment later *)
            let rec gone tries =
              if Engine.index_names ~unfinished:true c <> Engine.index_names c then
                if tries = 0 then failwith "a part of an index is left" else begin Eio_unix.sleep 0.01; gone (tries - 1) end
            in
            gone 1000;
            Engine.drop_index db c ~name:"i")
      in
      let insert ?tx id = ignore (Engine.insert db ?tx c (document id)) in
      let update ?(multi = false) ?(upsert = false) q u = ignore (Engine.update db c ~multi ~upsert (d q) (d u)) in
      writes "one" 1 insert;
      writes "a large one" 1 (fun id -> ignore (Engine.insert db c (d [ ("_id", i id); ("x", s (String.make 300_000 'x')); ("n", i 5) ])));
      writes "many" 60 (fun id -> List.iter (Result.iter_error raise) (Engine.insert_many db c (List.init 60 (fun k -> document (id + k)))));
      writes "a change" 0 (fun id -> update [ ("_id", i 7) ] [ ("$inc", d [ ("n", i 1) ]); ("$set", d [ ("t", s (Printf.sprintf "other words %d" id)) ]) ]);
      writes "a new one, if there is none" 1 (fun id -> update ~upsert:true [ ("_id", i id) ] [ ("$set", d [ ("n", i 1) ]) ]);
      writes "changes" 0 (fun _ -> update ~multi:true [ ("g", i 4) ] [ ("$inc", d [ ("n", i 1) ]) ]);
      writes "together, but for a part" 2 (fun id ->
          Engine.together db (fun tx ->
              insert ~tx id;
              (try Engine.part tx (fun tx -> insert ~tx (id + 1); raise Exit) with Exit -> ());
              Engine.part tx (fun tx -> insert ~tx (id + 2))));
      writes "an index" 0 (fun _ -> index db c "i" [ ("g", i 1); ("n", i 1) ]; Engine.drop_index db c ~name:"i");
      writes "a collection" 0 (fun id ->
          let other = Engine.collection db (Printf.sprintf "c%d" id) in
          ignore (Engine.insert db other (document 1));
          Engine.drop_collection db (Engine.name other)))

(* Whoever catches it in the middle of a transaction can go on, but nothing is committed if the write had begun. *)
let%test_unit "no half of a write is committed" =
  with_documents (fun db c ->
      with_columns db c @@ fun () ->
      let next = ref 1000 in
      let through what transaction =
        let halves = ref 0 in
        let rec go n =
          next := !next + 10;
          let missing = ref 0 and all = List.init 10 (( + ) !next) in
          let some insert =
            let attempt ids = try insert ids with Out_of_memory -> () in
            attempt [ !next ];
            Scarce.after n false;
            attempt (List.init 8 (( + ) (!next + 1)));
            missing := Scarce.enough ();
            attempt [ !next + 9 ]
          in
          let is_done = match transaction some with () -> true | exception Out_of_memory -> incr halves; false in
          let there = List.length (List.filter (fun id -> Engine.count db c (one id) = 1) all) in
          let told = Printf.sprintf "%s, without memory once after %d times: %d of 10" what n there in
          if not (if is_done then there = 10 || there = 2 else there = 0) then fail told;
          if not (Check.is_sound (Engine.check db c)) then fail (told ^ ", and it is not sound");
          if !missing > 0 then go (n + 1)
        in
        go 0;
        if !halves = 0 then fail (what ^ ": it was always refused before anything was written")
      in
      let insert db ?tx c ids = List.iter (Result.iter_error raise) (Engine.insert_many db ?tx c (List.map document ids)) in
      through "a function" (fun some -> Engine.together db (fun tx -> some (insert db ~tx c)));
      through "one that is ended by hand" (fun some -> let tx = Engine.begin_txn db in some (insert db ~tx c); Engine.commit_txn db tx);
      through "a draft" (fun some -> let draft = Engine.draft db in some (insert draft (Engine.collection draft "c")); Engine.commit_draft draft ()))

let%test_unit "who observes hears of it all the same" =
  with_documents (fun db c ->
      let shown = Hashtbl.create 64 and counted = ref 0 and turn = ref 0 in
      let id doc = Bson.get doc "_id" in
      let added doc = Hashtbl.replace shown (id doc) doc and removed doc = Hashtbl.remove shown (id doc) in
      ignore (Engine.observe db c (Backend.query ()) (Observer.by_document ~added ~changed:(fun doc _ -> added doc) ~removed) : unit -> unit);
      ignore (Engine.observe_count db c (d []) (( := ) counted) : unit -> unit);
      (* so many that they are not kept in memory, but compared page by page *)
      let more_than_1000_changes ~begins =
        incr turn;
        Engine.together db (fun tx ->
            for _ = 1 to 4 do ignore (Engine.update db ~tx c ~multi:true ~upsert:false (d []) (d [ ("$inc", d [ ("g", i 1) ]) ])) done;
            ignore (Engine.insert db ~tx c (document (300 + !turn)));
            begins ())
      in
      each_from "very many changes" more_than_1000_changes ~sound:(fun _ ->
          goes_on db c;
          let heard, told = Eio.Promise.create () in
          Engine.fence c (Eio.Promise.resolve told);
          Eio.Promise.await heard;
          let docs = Engine.find db c (d []) in
          let is_shown doc = Option.fold ~none:false ~some:(Bson.same doc) (Hashtbl.find_opt shown (id doc)) in
          if not (List.length docs = Hashtbl.length shown && List.length docs = !counted && List.for_all is_shown docs) then
            failwith (Printf.sprintf "%d documents, %d shown, %d counted" (List.length docs) (Hashtbl.length shown) !counted)))

(* f new_one within, where [within dir g] opens the database of a directory for g, and closes it *)
let with_databases f =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  with_directory (fun home ->
      let dirs = ref 0 in
      let new_one () = incr dirs; Filename.concat home (string_of_int !dirs) in
      let within ?(durability = Store.No_sync) dir g =
        let db = Engine.open_ ~sw ~durability dir in
        Fun.protect ~finally:(fun () -> Engine.close db) (fun () -> g db (Engine.collection db "c"))
      in
      f new_one { within })

let%test_unit "a new database is there or not, and one that was there stays" =
  with_databases (fun new_one { within } ->
      let there dir = within dir (fun db c -> Engine.count db c (d [])) in
      let dir = ref (new_one ()) in
      each "a new one" (fun () -> within !dir (fun db c -> ignore (Engine.insert db c (document 1)))) ~sound:(fun result ->
          let n = there !dir in
          if n <> 1 && (n > 1 || Result.is_ok result) then failwith (Printf.sprintf "it has %d" n);
          dir := new_one ());
      ignore (within !dir (fun db c -> Engine.insert_many db c (List.init 100 document)));
      each "one that was there" (fun () -> if there !dir <> 100 then failwith "it has less") ~sound:(fun _ -> if there !dir <> 100 then failwith "it has less now"))

(* The thread that saves needs some for the first time. If it could not get that, it would seem to all that the disk had failed. *)
let%test_unit "whoever waits for the disk finds it as good as before" =
  with_databases (fun new_one { within } ->
      let dir = new_one () in
      let rec go n =
        let missing =
          within ~durability:Full dir (fun db c ->
              Scarce.after n false;
              (try ignore (Engine.insert db c (document (2 * n))) with Out_of_memory -> ());
              let missing = Scarce.enough () in
              ignore (Engine.insert db c (document ((2 * n) + 1)));
              missing)
        in
        if missing > 0 then go (n + 1)
      in
      go 0)

let () = exit (run ())
