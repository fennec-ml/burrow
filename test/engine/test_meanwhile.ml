(* Whatever becomes of a collection, its indexes and all others while it is read: what is found is as it was when that began, and nothing is read twice. *)
open Support

let many = 3_000
let put db name docs = List.iter (function Ok _ -> () | Error e -> raise e) (Engine.insert_many db (Engine.collection db name) docs)
let fill db name of_ = put db name (List.init many (fun n -> d (("_id", i n) :: of_ n)))
let above n = d [ ("n", d [ ("$gte", i n) ]) ]
let group = d [ ("$group", d [ ("_id", s "$n"); ("all", d [ ("$sum", i 1) ]) ]) ]
let view stages = Kind.view ~on:"t" stages
let drop db = List.iter (Engine.drop_collection db)

let with_some f =
  with_db (fun db ->
      fill db "t" (fun n -> [ ("n", i (n mod 100)) ]);
      fill db "beside" (fun n -> [ ("k", i (n mod 100)) ]);
      List.iter (fun (name, field) -> index db (Engine.collection db name) [ (field, up) ]) [ ("t", "n"); ("beside", "k") ];
      Engine.create_collection db (Engine.collection db "view") ~kind:(view [ d [ ("$match", above 50) ] ]) ();
      f db (Engine.collection db "t"))

let reads db c =
  let lookup = d [ ("$lookup", d [ ("from", s "beside"); ("localField", s "n"); ("foreignField", s "k"); ("as", s "those") ]) ] in
  let some = d [ ("$match", d [ ("_id", d [ ("$lt", i 200) ]) ]) ] in
  [ ("all of them", fun pace -> Engine.find db ~pace c all);
    ("some, by an index", fun pace -> Engine.find db ~pace ~sort:(d [ ("n", down) ]) c (above 10));
    ("how many", fun pace -> [ Bson.int (Engine.count db ~pace c (d [ ("_id", d [ ("$gte", i 5) ]); ("n", d [ ("$gte", i 10) ]) ])) ]);
    ("their values", fun pace -> Engine.distinct db ~pace c "n" (d [ ("_id", d [ ("$gte", i 5) ]) ]));
    ("groups", fun pace -> Engine.aggregate db ~pace c [ group; d [ ("$sort", d [ ("_id", i 1) ]) ] ]);
    ("with those of others", fun pace -> Engine.aggregate db ~pace c [ some; lookup; d [ ("$unionWith", s "beside") ] ]);
    ("a view", fun pace -> Engine.find db ~pace (Engine.collection db "view") all);
    ("a view, by a pipeline", fun pace -> Engine.aggregate db ~pace c [ some; d [ ("$unionWith", s "view") ] ]) ]

let changes =
  let others _ = [ ("n", i 7); ("k", i 7); ("other", i 1) ] in
  [ ("they are dropped", fun db -> drop db [ "t"; "beside"; "view" ]);
    ("they are others", fun db -> drop db [ "t"; "beside"; "view" ]; List.iter (fun name -> fill db name others) [ "view"; "beside"; "t" ]);
    ("others have their tables", fun db -> drop db [ "beside"; "t" ]; List.iter (fun name -> fill db name others) [ "a"; "b"; "c" ]);
    ("their indexes are dropped", fun db -> List.iter (fun name -> Engine.drop_indexes db (Engine.collection db name)) [ "t"; "beside" ]);
    ("others have the tables of these", fun db ->
        List.iter (fun name -> Engine.drop_indexes db (Engine.collection db name)) [ "t"; "beside" ];
        List.iter (fun field -> index db (Engine.collection db "beside") [ (field, up) ]) [ "x"; "y"; "z" ]);
    ("they have other names", fun db -> Engine.rename_collection db "t" ~into:"was"; Engine.rename_collection db ~replace:true "beside" ~into:"was");
    ("the view shows others", fun db -> drop db [ "view" ]; Engine.create_collection db (Engine.collection db "view") ~kind:(view [ d [ ("$limit", i 1) ] ]) ()) ]

(* each of them has begun, and none is over, when it happens *)
let%test_unit "it is found as it was" =
  List.iter
    (fun (happens, change) ->
      with_some (fun db c ->
          let reads = reads db c and begun = ref 0 and changed, over = Eio.Promise.create () in
          let show found = Printf.sprintf "%d, from %s on" (List.length found) (match found with [] -> "none" | first :: _ -> Bson.to_string first) in
          let expected = List.map (fun (_, read) -> read ignore) reads in
          let one (what, read) expected () =
            let has_begun = ref false in
            let pace () = if not !has_begun then begin has_begun := true; incr begun; Eio.Promise.await changed end in
            check_eq (what ^ ", while " ^ happens) ~show ~equal:(List.equal Bson.same) ~expected ~got:(read pace)
          in
          let happen () =
            for _ = 1 to 10 do Eio.Fiber.yield () done;
            check_eq "all have begun" ~show:string_of_int ~expected:(List.length reads) ~got:!begun;
            change db;
            Eio.Promise.resolve over ()
          in
          Eio.Fiber.all (happen :: List.map2 one reads expected)))
    changes

let%test_unit "it ends, however often others make and drop collections" =
  with_some (fun db c ->
      let number = check_eq ~show:string_of_int in
      let read between =
        let turns = ref 0 in
        let pace () = incr turns; if !turns > many then fail "it is begun again and again"; between () in
        number "documents" ~expected:many ~got:(List.length (Engine.find db ~pace c all));
        !turns
      in
      let make_and_drop () = fill db "another" (fun _ -> []); drop db [ "another" ] in
      let alone = read ignore in
      check (Printf.sprintf "others can go on %d times" alone) (alone > 5);
      number "and no more often" ~expected:alone ~got:(read make_and_drop))

let%test_unit "an index is built meanwhile, and has all of its entries" =
  with_some (fun db c ->
      let built = ref false in
      let make_and_drop () = while not !built do fill db "another" (fun _ -> []); drop db [ "another" ]; Eio.Fiber.yield () done in
      let write () = for n = many to many + 200 do ignore (Engine.insert db c (d [ ("_id", i n); ("m", i n) ])); Eio.Fiber.yield () done in
      Eio.Fiber.all [ (fun () -> index db c [ ("m", up); ("n", up) ]; built := true); make_and_drop; write ];
      check "it is whole" (Check.is_sound (Engine.check db c)))

(* Each has documents of one kind only, and takes the place of the one before it, whose tables the next one gets. *)
let%test_unit "in other domains, too" =
  with_db (fun db ->
      let size = 500 and c = Engine.collection db "t" in
      let another kind =
        put db "next" (List.init size (fun n -> d [ ("_id", i n); ("kind", i kind); ("n", i n) ]));
        index db (Engine.collection db "next") [ ((if kind mod 2 = 0 then "n" else "kind"), up) ];
        Engine.rename_collection db ~replace:true "next" ~into:"t"
      in
      another 0;
      let over = Atomic.make false and wrong = Atomic.make 0 and right = Atomic.make 0 in
      let of_one_kind docs = List.length docs = size && List.length (List.sort_uniq compare (List.map (fun doc -> Bson.get_int doc "kind") docs)) = 1 in
      let by_kind = d [ ("$group", d [ ("_id", s "$kind"); ("all", d [ ("$sum", i 1) ]) ]) ] in
      let one_group () = match Engine.aggregate db c [ by_kind ] with [ one ] -> Bson.get_int one "all" = Some size | _ -> false in
      let reader () =
        while not (Atomic.get over) do
          let is_right = of_one_kind (Engine.find db c all) && of_one_kind (Engine.find db c (above 0)) && one_group () in
          Atomic.incr (if is_right then right else wrong)
        done
      in
      let readers = List.init 2 (fun _ -> Domain.spawn reader) in
      let kind = ref 0 in
      let many_others () = while Atomic.get right + Atomic.get wrong < 200 || !kind < 200 do incr kind; another !kind done in
      Fun.protect many_others ~finally:(fun () -> Atomic.set over true);
      Eio_unix.run_in_systhread (fun () -> List.iter Domain.join readers);
      check_eq "wrong answers" ~show:string_of_int ~expected:0 ~got:(Atomic.get wrong))
