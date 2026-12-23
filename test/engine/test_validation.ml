(* What a collection demands of its documents, and who hears of those that do not fit. *)

open Support

let doc n more = d (("_id", i n) :: more)
let adult = d [ ("age", d [ ("$gte", i 18) ]) ]
let change db ?tx c id fields = ignore (Engine.update db ?tx c ~multi:false ~upsert:false (d [ ("_id", i id) ]) (set fields))
let insert db ?tx c n fields = ignore (Engine.insert db ?tx c (doc n fields))

let%test_unit "what does not fit is refused, or what did before may stay so" =
  with_docs [ doc 1 []; doc 2 [ ("age", i 20) ] ] (fun db c ->
      Engine.set_validation db c (Validation.make adult);
      refused 121 (fun () -> insert db c 3 []);
      refused 121 (fun () -> change db c 2 [ ("age", i 0) ]);
      refused 121 (fun () -> change db c 1 [ ("x", i 0) ]);
      check "what is there already is counted" ((Engine.check db c).invalid = 1);
      Engine.set_validation db c (Validation.make ~level:Moderate adult);
      refused 121 (fun () -> insert db c 3 []);
      refused 121 (fun () -> change db c 2 [ ("age", i 0) ]);
      change db c 1 [ ("x", i 0) ];
      Engine.set_validation db c (Validation.make ~level:Off adult);
      insert db c 3 [];
      check "and nothing fits badly where nothing is asked" ((Engine.check db c).invalid = 0);
      Engine.set_validation db c None;
      insert db c 4 [])

let%test_unit "a transaction tells which one it was, and can write without being asked" =
  with_docs [ doc 1 [ ("age", i 20) ]; doc 2 [ ("age", i 30) ] ] (fun db c ->
      Engine.set_validation db c (Validation.make adult);
      let id_of_invalid tx = Option.bind (Engine.invalid tx) (fun doc -> Bson.get doc "_id") in
      Engine.together db (fun tx ->
          Engine.unchecked tx (fun tx -> change db ~tx c 1 [ ("age", i 0) ]);
          refused 121 (fun () -> insert db ~tx c 3 []);
          check "an insert" (id_of_invalid tx = Some (i 3));
          refused 121 (fun () -> Engine.part tx (fun tx -> change db ~tx c 2 [ ("age", i 1) ]));
          check "in a part of it" (id_of_invalid tx = Some (i 2))))

let%test_unit "a warning goes to who asks for it" =
  with_db (fun db ->
      let c = Engine.collection db "t" and heard = ref [] in
      let hearing f = heard := []; Engine.together db ~alone:true (fun tx -> Engine.on_misfit tx (fun doc -> heard := doc :: !heard) f) in
      Engine.set_validation db c (Validation.make ~action:Warn adult);
      insert db c 1 [];
      check "nobody has asked" (!heard = []);
      hearing (fun tx -> insert db ~tx c 2 []; insert db ~tx c 3 [ ("age", i 18) ]; change db ~tx c 3 [ ("age", i 2) ]);
      check_docs "in the order in which they were written" [ doc 2 []; doc 3 [ ("age", i 2) ] ] (List.rev !heard);
      check "all of them are there, and are counted" ((Engine.check db c).invalid = 3);
      Engine.set_validation db c (Validation.make ~level:Moderate adult);
      hearing (fun tx -> change db ~tx c 1 [ ("x", i 1) ]);
      check "it asks for no word" (!heard = []))

let%test_unit "an expression that cannot be computed is not met" =
  with_docs [ doc 1 [ ("a", i 1); ("b", i 1) ] ] (fun db c ->
      Engine.set_validation db c (Validation.make (d [ ("$expr", d [ ("$divide", l [ s "$a"; s "$b" ]) ]) ]));
      insert db c 2 [ ("a", i 1); ("b", i 2) ];
      refused 121 (fun () -> insert db c 3 [ ("a", i 1); ("b", i 0) ]);
      refused 121 (fun () -> change db c 1 [ ("b", i 0) ]))

let%test_unit "a rule is about one document by itself" =
  let expr e = d [ ("$expr", e) ] in
  let wrong n rule = refused n (fun () -> Validation.make rule) in
  wrong 5626500 (d [ ("a", d [ ("$near", l [ i 0; i 0 ]) ]) ]);
  wrong 2 (d [ ("$or", l [ d [ ("$where", s "true") ] ]) ]);
  wrong 3040500 (d [ ("$sampleRate", Float 0.5) ]);
  wrong 3040500 (expr (d [ ("$lt", l [ d [ ("$rand", d []) ]; i 1 ]) ]));
  check "a word is not an operator" (Validation.make (expr (d [ ("$eq", l [ s "$a"; d [ ("$literal", d [ ("$rand", i 1) ]) ] ]) ])) <> None)

let%test_unit "the options are listed as MongoDB does it" =
  with_db (fun db ->
      let names kind =
        let c = Engine.collection db (string_of_int (Hashtbl.hash kind)) in
        Engine.create_collection db c ?validation:(Validation.make ~action:Error_and_log adult) ~kind ();
        String.concat " " (List.map fst (Bson.fields (Engine.options c)))
      in
      let is what expected kind = check_eq what ~show:Fun.id ~expected ~got:(names kind) in
      is "a capped one" "capped size validator validationAction" (Kind.capped 1000);
      is "a clustered one" "validator validationAction clusteredIndex" (Kind.clustered ()))

let () = exit (run ())
