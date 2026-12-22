(* What a collection does, wherever it is. The same checks run on every kind of database. *)

open Burrow_db

exception Boom

let query = Backend.query
let doc = Bson.doc
let str = Bson.str
let int = Bson.int
let equal what expected got = Hunt_unit.check_eq what ~expected ~got
let person name = doc [ ("name", str name) ]
let all c = find c (query ())
let names c = List.sort compare (List.filter_map (fun d -> Bson.get_string d "name") (all c))
let set fields = doc [ ("$set", doc fields) ]
let failing f = match transaction (fun () -> f (); raise Boom) with () -> () | exception Boom -> ()

let crud c =
  let ada = insert c (doc [ ("name", str "ada"); ("age", int 36) ]) in
  equal "an id given is kept" "bob" (insert c (doc [ ("_id", str "bob"); ("name", str "bob"); ("age", int 20) ]));
  equal "count" 2 (count c (doc []));
  let get id = find_one c (query ~selector:(doc [ ("_id", str id) ]) ()) in
  equal "find by the id that insert returned" (Some "ada") (Option.bind (get ada) (fun d -> Bson.get_string d "name"));
  equal "nothing found" None (get "nobody");
  equal "update one" 1 (update c ~multi:false ~upsert:false (doc [ ("_id", str "bob") ]) (set [ ("age", int 21) ]));
  equal "updated" (Some 21) (Option.bind (get "bob") (fun d -> Bson.get_int d "age"));
  equal "upsert" 1 (update c ~multi:false ~upsert:true (person "cy") (set [ ("age", int 5) ]));
  equal "upserted from the selector" [ "ada"; "bob"; "cy" ] (names c);
  equal "sort, skip and limit" [ Some "bob" ]
    (List.map (fun d -> Bson.get_string d "name") (find c (query ~sort:(doc [ ("age", int 1) ]) ~skip:1 ~limit:1 ())));
  equal "distinct" 3 (List.length (distinct c "age" (doc [])));
  let total = doc [ ("$group", doc [ ("_id", Bson.Null); ("n", doc [ ("$sum", str "$age") ]) ]) ] in
  equal "aggregate" [ Some 62 ] (List.map (fun d -> Bson.get_int d "n") (aggregate c [ total ]));
  equal "remove" 3 (remove c (doc []));
  equal "all gone" 0 (count c (doc []))

let indexes c =
  ensure_index c ~name:"email" ~keys:(doc [ ("email", int 1) ]) ~unique:true ~sparse:true;
  ensure_index c ~name:"email" ~keys:(doc [ ("email", int 1) ]) ~unique:true ~sparse:true;
  equal "declared once" 1 (List.length (List.filter (( = ) "email") (index_names c)));
  ignore (insert c (doc [ ("email", str "a@b") ]));
  equal "a second one is refused" true (Option.is_some (Hunt_unit.raised (fun () -> insert c (doc [ ("email", str "a@b") ]))));
  ignore (insert c (doc []));
  ignore (insert c (doc []));
  equal "sparse: documents without it are not in the way" 3 (count c (doc []));
  equal "found through it" 1 (List.length (find c (query ~selector:(doc [ ("email", str "a@b") ]) ())));
  drop_index c ~name:"email";
  drop_index c ~name:"email";
  equal "dropped" false (List.mem "email" (index_names c))

let validator c =
  let title = doc [ ("bsonType", str "string"); ("minLength", int 3) ] in
  let schema = doc [ ("bsonType", str "object"); ("required", Bson.array [ str "title" ]); ("properties", doc [ ("title", title) ]) ] in
  ensure_validator c (Some (doc [ ("$jsonSchema", schema) ]));
  ignore (insert c (doc [ ("title", str "hello") ]));
  let refused d = Option.is_some (Hunt_unit.raised (fun () -> insert c (doc d))) in
  equal "wrong type" true (refused [ ("title", int 7) ]);
  equal "too short" true (refused [ ("title", str "x") ]);
  equal "missing" true (refused []);
  equal "only the valid one is there" 1 (count c (doc []))

let transactions c =
  transaction (fun () ->
      ignore (insert c (person "ada"));
      equal "it reads its own writes" 1 (count c (doc [])));
  equal "committed" [ "ada" ] (names c);
  failing (fun () ->
      ignore (insert c (person "bob"));
      ignore (update c ~multi:true ~upsert:false (person "ada") (set [ ("name", str "eve") ]));
      equal "changes show inside" [ "bob"; "eve" ] (names c);
      ignore (remove c (person "eve")));
  equal "all of it rolled back" [ "ada" ] (names c);
  failing (fun () -> transaction (fun () -> ignore (insert c (person "inner"))));
  equal "an inner one does not commit on its own" [ "ada" ] (names c);
  let ran = ref [] in
  let later name () = ran := name :: !ran in
  failing (fun () -> on_commit (later "never"));
  transaction (fun () ->
      on_commit (later "first");
      transaction (fun () -> on_commit (later "second"));
      on_commit (fun () -> failwith "one that fails");
      equal "nothing runs before the commit" [] !ran);
  equal "after the commit, in order" [ "first"; "second" ] (List.rev !ran);
  on_commit (later "third");
  equal "at once outside" "third" (List.hd !ran)

(* [settle until] waits for changes that come over a network *)
let live c ~settle =
  let seen = Hashtbl.create 8 in
  let watch q =
    observe_changes c q
      ~added:(fun id d -> Hashtbl.replace seen id d)
      ~changed:(fun id fields cleared ->
        Hashtbl.replace seen id (Query.Diff.merge_doc (Hashtbl.find seen id) ~updated:(Bson.fields fields) ~removed:cleared))
      ~removed:(Hashtbl.remove seen)
  in
  let adults () = List.sort compare (Hashtbl.fold (fun _ d acc -> Option.get (Bson.get_string d "name") :: acc) seen []) in
  let sees what expected =
    settle (fun () -> adults () = expected);
    equal what expected (adults ())
  in
  let add name age = ignore (insert c (doc [ ("_id", str name); ("name", str name); ("age", int age) ])) in
  let age name n = ignore (update c ~multi:false ~upsert:false (doc [ ("_id", str name) ]) (set [ ("age", int n) ])) in
  add "ada" 36;
  add "kid" 9;
  let h = watch (query ~selector:(doc [ ("age", doc [ ("$gte", int 18) ]) ]) ()) in
  equal "what is there comes first, before it returns" [ "ada" ] (adults ());
  add "bob" 40;
  sees "one that is added" [ "ada"; "bob" ];
  age "kid" 18;
  sees "one that comes in" [ "ada"; "bob"; "kid" ];
  age "ada" 3;
  sees "one that leaves" [ "bob"; "kid" ];
  ignore (remove c (doc [ ("_id", str "bob") ]));
  sees "one that is removed" [ "kid" ];
  failing (fun () -> add "ghost" 50);
  add "last" 60;
  sees "one that rolled back is not there" [ "kid"; "last" ];
  h.stop ();
  add "after" 70;
  equal "nothing after stop" [ "kid"; "last" ] (adults ())

let window c ~settle =
  let seen = Hashtbl.create 8 in
  let ranks () = List.sort compare (Hashtbl.fold (fun _ d acc -> Option.get (Bson.get_int d "n") :: acc) seen []) in
  let sees what expected =
    settle (fun () -> ranks () = expected);
    equal what expected (ranks ())
  in
  let add n = ignore (insert c (doc [ ("_id", str (string_of_int n)); ("n", int n) ])) in
  List.iter add [ 10; 20; 30 ];
  let h =
    observe_changes c
      (query ~sort:(doc [ ("n", int 1) ]) ~limit:2 ())
      ~added:(Hashtbl.replace seen)
      ~changed:(fun _ _ _ -> ())
      ~removed:(Hashtbl.remove seen)
  in
  equal "the first two" [ 10; 20 ] (ranks ());
  add 5;
  sees "one comes in, another falls out" [ 5; 10 ];
  ignore (remove c (doc [ ("n", int 5) ]));
  sees "the next one moves up" [ 10; 20 ];
  h.stop ()

let run ?(settle = fun _ -> ()) db =
  let on name check = check (collection db name) in
  on "crud" crud;
  on "indexes" indexes;
  on "validator" validator;
  on "transactions" transactions;
  on "live" (live ~settle);
  on "window" (window ~settle)
