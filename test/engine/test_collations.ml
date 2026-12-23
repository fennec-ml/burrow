(* Texts that go by a collation: which are the same, and in what order. *)
open Support

let collation ?(more = []) locale strength = d ([ ("locale", s locale); ("strength", i strength) ] @ more)
let any_case = collation "en" 2
let bytes = d [ ("locale", s "simple") ]
let vars by = Query.Vars.make ~collation:by []
let doc n more = d (("_id", i n) :: more)

let index ?(unique = false) ?by db c keys =
  let name = String.concat "_" (List.map (fun (field, v) -> field ^ Bson.to_string v) keys) ^ Option.fold ~none:"" ~some:Bson.to_string by in
  Engine.ensure_index db c ?collation:by ~name ~keys:(d keys) ~unique ~sparse:false

let made ?(by = any_case) db name = let c = Engine.collection db name in Engine.ensure_collation db c by; c
let stage ?by db c q = Option.get (Bson.get_string (Engine.explain db ?vars:(Option.map vars by) c q) "stage")
let named name = d [ ("name", s name) ]
let people = List.mapi (fun n name -> doc n [ ("name", s name) ]) [ "ada"; "Bob"; "Ada"; "carl"; "\u{c4}nne" ]
let fill db c docs = List.iter (fun doc -> ignore (Engine.insert db c doc)) docs

let%test_unit "a mail address is somebody's, however it is written" =
  with_docs [ doc 1 [ ("mail", s "Ada@Example.com") ]; doc 2 [ ("mail", s "bob@example.com") ]; doc 3 [ ("mail", i 5) ] ] (fun db c ->
      index ~unique:true ~by:any_case db c [ ("mail", up) ];
      let mail text = d [ ("mail", s text) ] in
      refused 11000 (fun () -> Engine.insert db c (doc 4 [ ("mail", s "ADA@example.COM") ]));
      refused 11000 (fun () -> Engine.update db c ~multi:false ~upsert:false (doc 2 []) (d [ ("$set", mail "ada@example.com") ]));
      ignore (Engine.update db c ~multi:false ~upsert:false (doc 1 []) (d [ ("$set", mail "ADA@EXAMPLE.com") ]));
      check_ids "found in any case" [ "1" ] (Engine.find db ~vars:(vars any_case) c (mail "ada@example.com"));
      check_ids "but not by those who do not say so" [] (Engine.find db c (mail "ada@example.com"));
      check "with the index" (stage ~by:any_case db c (mail "ada@example.com") = "IXSCAN");
      check "which has no texts for the others" (stage db c (mail "ada@example.com") = "COLLSCAN" && stage ~by:(collation "en" 3) db c (mail "ada@example.com") = "COLLSCAN");
      check "but numbers" (stage db c (d [ ("mail", i 5) ]) = "IXSCAN"))

let%test_unit "an index of some documents" =
  let of_name n name = doc n [ ("name", s name); ("n", i 1) ] in
  with_docs [ of_name 1 "Ada"; of_name 2 "bob"; of_name 3 "Bob" ] (fun db c ->
      Engine.ensure_index db c ~collation:any_case ~name:"n_1" ~keys:(d [ ("n", up) ]) ~partial:(named "ADA") ~unique:true ~sparse:false;
      refused 11000 (fun () -> Engine.insert db c (of_name 4 "aDA"));
      ignore (Engine.insert db c (of_name 4 "bOB"));
      let asked name = d [ ("n", i 1); ("name", name) ] and as_said ?by q = Engine.find db ?vars:(Option.map vars by) c q in
      let ada = asked (s "ada") and less = asked (d [ ("$lt", s "a") ]) in
      check "it has all of them" (stage ~by:any_case db c ada = "IXSCAN");
      check_ids "that are the same" [ "1" ] (as_said ~by:any_case ada);
      check "or perhaps not, by the bytes" (stage db c less = "COLLSCAN");
      check_ids "which are less" [ "1"; "3" ] (as_said less))

let%test_unit "a symbol has no place in an index with one" =
  with_docs people (fun db c ->
      let refuses n v = refused 201 (fun () -> Engine.insert db c (doc n [ ("name", v) ])) and symbol = Bson.Symbol "x" in
      index db c [ ("name", up) ];
      ignore (Engine.insert db c (doc 5 [ ("name", symbol) ]));
      refused 201 (fun () -> index ~by:any_case db c [ ("name", up) ]);
      ignore (Engine.remove db c (doc 5 []));
      index ~by:any_case db c [ ("name", up) ];
      List.iteri (fun n v -> refuses (5 + n) v) [ symbol; l [ i 1; symbol ]; d [ ("k", l [ symbol ]) ] ];
      ignore (Engine.insert db c (doc 5 [ ("other", symbol) ]));
      check_ids "a comparison takes it for a text" [ "5" ] (Engine.find db ~vars:(vars any_case) c (d [ ("other", s "X") ])))

let%test_unit "a collection with one" =
  let dir = directory () in
  let ask db c =
    check_ids "asked without a word" [ "0"; "2" ] (Engine.find db c (named "ADA"));
    check_ids "by its bytes" [] (Engine.find db ~vars:(vars bytes) c (named "ADA"));
    check_ids "in order" [ "0"; "2"; "4"; "1"; "3" ] (Engine.find db c ~sort:(d [ ("name", up); ("_id", up) ]) all);
    check "counted" (Engine.count db c (named "ADA") = 2);
    check "each once" (Engine.distinct db c "name" all = [ s "ada"; s "\u{c4}nne"; s "Bob"; s "carl" ]);
    check "by its index" (stage db c (named "ADA") = "IXSCAN")
  in
  with_db ~dir (fun db ->
      let c = made db "t" in
      Engine.ensure_collation db c any_case;
      refused 48 (fun () -> Engine.ensure_collation db c (collation "en" 1));
      refused 48 (fun () -> ignore (made db ~by:bytes "t"));
      fill db c people;
      Engine.ensure_index db c ~name:"name_1" ~keys:(d [ ("name", up) ]) ~unique:false ~sparse:false;
      ask db c;
      ignore (Engine.insert db c (d [ ("_id", s "x") ]));
      refused 11000 (fun () -> Engine.insert db c (d [ ("_id", s "X") ]));
      check_ids "its _id too" [ "\"x\"" ] (Engine.find db c (d [ ("_id", s "X") ]));
      ignore (Engine.remove db c (d [ ("_id", s "X") ])));
  with_db ~dir (fun db -> ask db (Engine.collection db "t"));
  with_db ~dir (fun db ->
      Engine.rename_collection db "t" ~into:"u";
      ask db (Engine.collection db "u");
      ignore (Engine.aggregate db (Engine.collection db "u") [ d [ ("$out", s "v") ] ]);
      check "what it is written into has its own" (Engine.collation (Engine.collection db "v") = None))

let spawn =
  again "makes" (fun dir _ ->
      with_db ~dir (fun db ->
          fill db (made db "t") people;
          Engine.create_collection db (Engine.collection db "v") ?collation:(vars any_case).collation ~kind:(Kind.view ~on:"t" []) ()))

let%test_unit "what another process has made is known" =
  let dir = directory () in
  with_db ~dir (fun db ->
      let c = Engine.collection db "t" and found = [ "0"; "2" ] in
      check_ids "there is none" [] (Engine.find db c (named "ADA"));
      let pid = spawn dir "" in
      check "it ended well" (Eio_unix.run_in_systhread (fun () -> ended pid) = WEXITED 0);
      check "how it compares" (Query.Collation.same (Engine.vars db c Query.Vars.none).collation (vars any_case).collation);
      check_ids "documents" found (Engine.find db c (named "ADA"));
      check "a view" (Engine.count db (Engine.collection db "v") (named "ADA") = 2))

let%test_unit "a view has its own, and no other" =
  with_docs people (fun db _ ->
      let view ?by name on = Engine.create_collection db (Engine.collection db name) ?collation:(Option.bind by (fun by -> (vars by).collation)) ~kind:(Kind.view ~on []) (); Engine.collection db name in
      let v = view ~by:any_case "v" "t" in
      check_ids "by it" [ "0"; "2" ] (Engine.find db v (named "ADA"));
      check_ids "said again" [ "0"; "2" ] (Engine.find db ~vars:(vars any_case) v (named "ADA"));
      List.iter (fun by -> refused 167 (fun () -> Engine.find db ~vars:(vars by) v (named "ADA"))) [ bytes; collation "en" 3 ];
      refused 167 (fun () -> view "w" "v");
      refused 167 (fun () -> view ~by:(collation "en" 1) "w" "v");
      let join from = [ d [ ("$lookup", d [ ("from", s from); ("localField", s "name"); ("foreignField", s "name"); ("as", s "it") ]) ] ] in
      refused 167 (fun () -> Engine.aggregate db (Engine.collection db "t") (join "v"));
      check "joined by it" (List.length (Engine.aggregate db ~vars:(vars any_case) (Engine.collection db "t") (join "v")) = 5))

(* Each of these was gone through again and again once, for each of its marks or its digits. *)
let%test_unit "a text that is made to take long takes as long as it is, and lets others go on" =
  let key more text = (Option.get (vars (collation ~more "en" 2)).collation).key text and many n text = String.concat "" (List.init n (fun _ -> text)) in
  let normal = [ ("normalization", Bson.bool true) ] and by_number = [ ("numericOrdering", Bson.bool true) ] and n = 60_000 in
  let asked = ref 0 in
  let long what more text =
    asked := 0;
    let made = key more text in
    check (Printf.sprintf "%s: %d questions" what !asked) (!asked > String.length text / 2000);
    made
  in
  let before = !Query.Pace.make_room in
  Query.Pace.make_room := (fun () -> incr asked);
  Fun.protect ~finally:(fun () -> Query.Pace.make_room := before) @@ fun () ->
  check "marks in any order" (long "marks" normal ("a" ^ many n "\u{301}\u{323}") = long "marks" normal ("a" ^ many n "\u{323}" ^ many n "\u{301}"));
  ignore (long "marks that can be one letter with the next one" [] (many n "\u{f71}"));
  let digits = many n "1234567" in
  check "a number" (long "digits" by_number (digits ^ "8") < long "digits" by_number (digits ^ "9") && long "digits" by_number ("00" ^ digits) = key by_number digits)

(* ---- at random ------------------------------------------------------------------------------------------ *)

let pick l = List.nth l (Random.int (List.length l))
let text () = s (pick [ "a"; "A"; "b"; "B"; "ab"; "Ab"; "a b"; "a-b"; "\u{e4}"; "a\u{308}"; "\u{c4}b"; "10"; "9"; ""; "c"; "ch"; "CH"; "d"; "h"; String.make 1500 'l' ])

(* An index takes no two arrays of a document. There are no symbols, for they are texts to a comparison and none to an index, with MongoDB too. *)
let value field =
  match Random.int 9 with
  | 0 -> i (Random.int 3)
  | 1 -> pick [ Bson.Null; Bson.bool true; Regex { pattern = "a"; options = "" }; Code "a" ]
  | 2 when field = "a" -> l (List.init (Random.int 3) (fun _ -> text ()))
  | 3 -> d [ ("k", text ()) ]
  | _ -> text ()

let some_of fields f = List.filter_map (fun name -> if Random.int 4 = 0 then None else Some (name, f name)) fields
let field () = pick [ "a"; "b"; "a.k" ]
let by () = pick [ any_case; collation "en" 1; collation "de" 3; collation "cs" 2; collation "en" 3 ~more:[ ("numericOrdering", Bson.bool true) ]; bytes ]
let maybe f = if Random.bool () then Some (f ()) else None

let condition () =
  match Random.int 9 with
  | 0 | 1 -> d [ (pick [ "$gt"; "$gte"; "$lt"; "$lte" ], value "a") ]
  | 2 -> d [ (pick [ "$in"; "$nin" ], l (List.init (Random.int 4) (fun _ -> value "a"))) ]
  | 3 -> d [ ("$ne", value "a") ]
  | 4 -> pick [ d [ ("$exists", Bson.bool false) ]; d [ ("$type", s "string") ]; d [ ("$regex", s "^a") ]; d [ ("$elemMatch", d [ ("$gte", text ()) ]) ] ]
  | 5 -> d [ ("$gte", text ()); ("$lt", text ()) ]
  | _ -> value "a"

(* what an expression compares with a constant *)
let rec expression depth =
  let path = s ("$" ^ field ()) and constant v = d [ ("$literal", v) ] in
  match Random.int (if depth = 0 then 5 else 7) with
  | 0 -> d [ ("$in", l [ path; constant (l (List.init (Random.int 4) (fun _ -> value "a"))) ]) ]
  | 5 | 6 -> d [ (pick [ "$and"; "$or" ], l [ expression (depth - 1); expression (depth - 1) ]) ]
  | _ -> d [ (pick [ "$eq"; "$ne"; "$gt"; "$gte"; "$lt"; "$lte" ], l (pick [ Fun.id; List.rev ] [ path; constant (value "a") ])) ]

let selector () =
  let fields = List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (Random.int 3) (fun _ -> (field (), condition ()))) in
  d (if Random.int 5 = 0 then ("$expr", expression 1) :: fields else fields)

let order () = d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (Random.int 3) (fun _ -> (field (), pick [ up; down ]))) @ [ ("_id", up) ])
let try_ f = match f () with v -> Ok v | exception Refused.Refused (n, _) -> Error n

(* more of them with BURROW_ROUNDS=1000 *)
let rounds = Option.value ~default:60 (Option.bind (Sys.getenv_opt "BURROW_ROUNDS") int_of_string_opt)

let%test_unit "no index changes an answer" =
  Random.init 1;
  let by_index = ref 0 in
  for round = 1 to rounds do
    with_db (fun db ->
        let usual = maybe by in
        let c = Engine.collection db "t" and m = Minimongo.create () in
        Option.iter (fun by -> Engine.ensure_collation db c by; Minimongo.ensure_collation m by) usual;
        for _ = 1 to Random.int 4 do
          let keys = List.map (fun (name, ()) -> (name, pick [ up; down ])) (some_of [ "a"; "b" ] ignore) in
          if keys <> [] then ignore (try_ (fun () -> index ?by:(maybe by) db c keys))
        done;
        let same what q expected got =
          let show = function Ok v -> Bson.to_string v | Error n -> Printf.sprintf "refused with %d" n in
          let told = Printf.sprintf "round %d, %s of %s in %s" round what (Bson.to_string q) (String.concat ", " (Option.fold ~none:"" ~some:Bson.to_string usual :: Engine.index_names c)) in
          check_eq told ~show ~equal:(Result.equal ~ok:Bson.same ~error:Int.equal) ~expected ~got
        in
        let write () =
          let q = selector () and by = maybe by in
          match Random.int 3 with
          | 0 -> same ("removed" ^ Option.fold ~none:"" ~some:Bson.to_string by) q (try_ (fun () -> i (Minimongo.remove ?collation:by m q))) (try_ (fun () -> i (Engine.remove db ?vars:(Option.map vars by) c q)))
          | _ ->
            let u = pick [ set [ ("a", value "a") ]; set [ ("b", value "b") ]; d [ ("$pull", d [ ("a", text ()) ]) ]; d [ ("$addToSet", d [ ("a", text ()) ]) ]; d [ ("$max", d [ ("b", text ()) ]) ] ] in
            (* one of them can refuse an update that the others have had already *)
            List.iter
              (fun doc ->
                let q = d [ ("_id", Option.get (Bson.get doc "_id")) ] in
                same (Bson.to_string u) q
                  (try_ (fun () -> i (Minimongo.update m ?collation:by q u)))
                  (try_ (fun () -> i (Engine.update db ?vars:(Option.map vars by) c ~multi:false ~upsert:false q u).matched)))
              (Result.value ~default:[] (try_ (fun () -> Minimongo.fetch (Minimongo.find m ~selector:q ?collation:by ()))))
        in
        for n = 1 to 40 do
          let doc = doc n (some_of [ "a"; "b" ] value) in
          same "insert" doc (try_ (fun () -> ignore (Minimongo.insert m doc); i n)) (try_ (fun () -> Engine.insert db c doc))
        done;
        for _ = 1 to 10 do write () done;
        for _ = 1 to 40 do
          let q = selector () and by = maybe by and sort = order () and skip = pick [ 0; 0; 3 ] and limit = pick [ 0; 0; 5 ] in
          let given = Option.map vars by in
          (match try_ (fun () -> stage ?by db c q) with Ok "COLLSCAN" | Error _ -> () | Ok _ -> incr by_index);
          let shown = d [ ("find", q); ("sort", sort); ("skip", i skip); ("limit", i limit); ("collation", Option.value ~default:Bson.Null by) ] in
          same "documents" shown
            (try_ (fun () -> l (Minimongo.fetch (Minimongo.find m ~selector:q ?collation:by ~sort ~skip ~limit ()))))
            (try_ (fun () -> l (Engine.find db ?vars:given c ~sort ~skip ~limit q)));
          same "count" shown (try_ (fun () -> i (Minimongo.count (Minimongo.find m ~selector:q ?collation:by ())))) (try_ (fun () -> i (Engine.count db ?vars:given c q)));
          (* which of the same texts it is depends on the index *)
          let key v = Query.Collation.value (Engine.vars db c (Option.value ~default:Query.Vars.none given)).collation v in
          let name = field () in
          same ("distinct " ^ name) shown
            (try_ (fun () -> l (List.map key (Minimongo.distinct m ~key:name ~selector:q ?collation:by ()))))
            (try_ (fun () -> l (List.map key (Engine.distinct db ?vars:given c name q))));
          let stages = [ d [ ("$match", q) ]; d [ ("$group", d [ ("_id", s ("$" ^ name)); ("n", d [ ("$sum", i 1) ]) ]) ] ] in
          let groups docs = l (List.sort Bson.compare (List.map (fun doc -> l (List.map (fun (_, v) -> key v) (Bson.fields doc))) docs)) in
          same ("groups of " ^ name) shown
            (try_ (fun () -> groups (Minimongo.aggregate ?collation:by m stages)))
            (try_ (fun () -> groups (Engine.aggregate db ?vars:given c stages)))
        done;
        List.iter (fun (i : Check.index) -> if i.wrong <> [] then fail (Printf.sprintf "round %d, %s: %s" round i.spec.name (String.concat ", " i.wrong))) (Engine.check db c).indexes)
  done;
  check (Printf.sprintf "%d by an index" !by_index) (!by_index > 5 * rounds)

(* Among many documents a group is found by jumps from one text to the next one that is not the same, and counted in the index. *)
let%test_unit "nor one of each group" =
  Random.init 3;
  with_db (fun db ->
      let c = Engine.collection db "t" and plain = Engine.collection db "plain" in
      let names = [ "a"; "b" ] and jumps = ref 0 in
      List.iter
        (fun (keys, by) -> index ?by db c (List.map (fun (name, dir) -> (name, i dir)) keys))
        [ ([ ("a", 1) ], Some any_case); ([ ("a", 1); ("n", -1) ], Some any_case); ([ ("b", -1); ("n", 1) ], Some (collation "en" 1)); ([ ("a", 1); ("b", 1) ], None) ];
      let few () = pick [ s "ada"; s "Ada"; s "ADA"; s "\u{e4}da"; s "bob"; s "Bob"; s "carl"; i 1; Bson.Null; d [ ("k", s "X") ]; d [ ("k", s "x") ] ] in
      for n = 1 to 2000 do
        let doc = doc n (("n", i (Random.int 500)) :: some_of names (fun _ -> few ())) in
        List.iter (fun c -> ignore (Engine.insert db c doc)) [ c; plain ]
      done;
      for _ = 1 to 300 do
        let by = pick [ any_case; any_case; collation "en" 1; bytes ] and name = pick names and dir = pick [ 1; -1 ] in
        let key = Query.Collation.value (vars by).collation and field = s ("$" ^ name) and stage name v = d [ (name, v) ] in
        let first = ("x", stage (pick [ "$first"; "$last" ]) (s "$$ROOT")) and count = ("n", stage "$sum" (i 1)) in
        let sort = stage "$sort" (d [ (name, i dir); ("n", i (pick [ 1; -1 ])); ("_id", i (pick [ 1; -1 ])) ]) in
        let before, folds = pick [ ([], []); ([], [ count ]); ([ sort ], [ first ]); ([ sort ], [ first; count ]); ([], [ ("x", stage (pick [ "$min"; "$max" ]) (s "$n")); count ]) ] in
        let before = if Random.bool () then before else stage "$match" (d [ (name, d [ (pick [ "$gte"; "$lt" ], few ()) ]) ]) :: before in
        let stages = before @ [ stage "$group" (d (("_id", pick [ field; d [ ("k", field) ] ]) :: folds)) ] in
        let effort = Effort.make () in
        (* which of the same texts it is depends on the index *)
        let ask ?effort c = l (List.sort Bson.compare (List.map (fun group -> l (key (Option.get (Bson.get group "_id")) :: List.tl (List.map snd (Bson.fields group)))) (Engine.aggregate db ?effort ~vars:(vars by) c stages))) in
        let expected = ask plain and got = ask ~effort c in
        if Effort.documents effort < 200 then incr jumps;
        check_eq (Bson.to_string (l (by :: stages))) ~show:Bson.to_string ~equal:Bson.same ~expected ~got
      done;
      check (Printf.sprintf "%d by jumps" !jumps) (!jumps > 40))
