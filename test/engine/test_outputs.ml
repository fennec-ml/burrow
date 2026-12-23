(* Pipelines that write: what they read stays as it was before, and is not held in memory if they write elsewhere. *)
open Support

let n = 10_000
let doc k = d [ ("_id", i k); ("n", i k); ("of", i (k mod 10)); ("text", s (String.make 200 'x')) ]
let set fields = d [ ("$set", d fields) ]
let one_more = set [ ("n", d [ ("$add", l [ s "$n"; i 1 ]) ]) ]
let into name = d [ ("$merge", d [ ("into", s name) ]) ]
let sum db c = match Engine.aggregate db c [ d [ ("$group", d [ ("_id", Null); ("n", d [ ("$sum", s "$n") ]) ]) ] ] with [ it ] -> Option.get (Bson.get_int it "n") | _ -> 0
let before = n * (n - 1) / 2

let with_many f = with_db (fun db -> let c = Engine.collection db "t" in ignore (Engine.insert_many db c (List.init n doc)); f db c)

(* the words that outlive the moment while something is done *)
let held f =
  let promoted () = (Gc.quick_stat ()).promoted_words in
  Gc.full_major ();
  let was = promoted () in
  ignore (f ());
  (promoted () -. was) /. float_of_int n

let%test_unit "what goes elsewhere is not held" =
  with_many (fun db c ->
      let few what f = let words = held f in check (Printf.sprintf "%s: %.0f words of each document" what words) (words < 30.) in
      let whole = held (fun () -> Engine.find db c all) in
      check (Printf.sprintf "a document has %.0f words" whole) (whole > 40.);
      few "$out" (fun () -> Engine.aggregate db c [ d [ ("$out", s "copy") ] ]);
      few "$out into one that is there" (fun () -> Engine.aggregate db c [ d [ ("$out", s "copy") ] ]);
      few "$merge" (fun () -> Engine.aggregate db c [ into "other" ]);
      few "an update of all" (fun () -> Engine.update db c ~multi:true ~upsert:false all (d [ ("$inc", d [ ("n", i 0) ]) ]));
      few "the removal of all" (fun () -> Engine.remove db c all);
      check "all arrived" (Engine.count db (Engine.collection db "copy") all = n && Engine.count db (Engine.collection db "other") all = n))

let%test_unit "what is read is as it was before" =
  with_many (fun db c ->
      index db c [ ("n", up) ];
      let others = Engine.collection db "others" in
      let gives what expected into stages = ignore (Engine.aggregate db c stages); check_eq what ~show:string_of_int ~expected ~got:(sum db into) in
      gives "$merge into itself" (before + n) c [ one_more; into "t" ];
      gives "in the order of the index that changes" (before + (2 * n)) c [ d [ ("$match", d [ ("n", d [ ("$gt", i 0) ]) ]) ]; one_more; into "t" ];
      gives "$out into itself" (before + (3 * n)) c [ one_more; d [ ("$out", s "t") ] ];
      gives "a union with what is not there yet" (before + (3 * n)) others [ d [ ("$unionWith", s "others") ]; d [ ("$out", s "others") ] ];
      Engine.create_collection db (Engine.collection db "seen") ~kind:(Kind.view ~on:"others" []) ();
      let join = d [ ("$lookup", d [ ("from", s "seen"); ("localField", s "_id"); ("foreignField", s "_id"); ("as", s "seen") ]) ] in
      gives "a view of it" (before + (4 * n)) others [ join; set [ ("n", d [ ("$add", l [ d [ ("$first", s "$seen.n") ]; i 1 ]) ]) ]; into "others" ])

let%test_unit "in a transaction, what it has written before" =
  with_many (fun db c ->
      Engine.together db (fun tx ->
          ignore (Engine.update db ~tx c ~multi:true ~upsert:false all (d [ ("$inc", d [ ("n", i 1) ]) ]));
          ignore (Engine.aggregate db ~tx c [ d [ ("$sort", d [ ("of", up); ("n", down) ]) ]; d [ ("$out", s "copy") ] ]));
      check_eq "is read" ~show:string_of_int ~expected:(before + n) ~got:(sum db (Engine.collection db "copy")))

let%test_unit "many change once" =
  with_many (fun db c ->
      index db c [ ("n", up) ];
      let r = Engine.update db c ~multi:true ~upsert:false (d [ ("n", d [ ("$gte", i 0) ]) ]) (d [ ("$inc", d [ ("n", i 1) ]) ]) in
      check "all of them" (r.matched = n && r.modified = n && sum db c = before + n);
      check "half of them go" (Engine.remove db c (d [ ("n", d [ ("$gt", i (n / 2)) ]) ]) = n / 2 && Engine.count db c all = n / 2))

let () = exit (run ())
