(* What MongoDB answered, see ../conformance, asked of the engine: with no index, and with several of each kind. *)
open Support

let kind db : Engine.collection Answers.kind =
  { find =
      (fun c (q : Backend.query) ->
        let found = Engine.find db c ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields q.selector in
        (* counting takes other ways *)
        if q.skip = 0 && q.limit = 0 && Engine.count db c q.selector <> List.length found then failwith "find and count differ";
        found);
    insert = (fun c d -> ignore (Engine.insert db c d));
    update = (fun c ~upsert ?filters q u -> let r = Engine.update db c ~multi:false ~upsert ?filters q u in ((if r.upserted = None then r.matched else 1), r.modified));
    aggregate = (fun c stages -> Engine.aggregate db c stages);
    distinct = (fun c key selector -> Engine.distinct db c key selector);
    index = (fun c spec -> Engine.create_index db c spec);
    clear = (fun c -> ignore (Engine.remove db c all)) }

(* the indexes a collection can have on these fields *)
let kinds fields =
  let each f = List.map f fields in
  let others f = List.filter (fun g -> g <> f) (List.filteri (fun i _ -> i < 3) fields) in
  [ ("without an index", []);
    ("with an index", each (fun f -> (false, [ (f, up) ])));
    ("with one downwards", each (fun f -> (false, [ (f, down) ])));
    ("with a sparse one", each (fun f -> (true, [ (f, up) ])));
    ("with wide ones", each (fun f -> (false, (f, up) :: List.map (fun g -> (g, down)) (others f)))) ]

let filled ?(indexes = []) db name =
  let c = Engine.collection db name in
  List.iter (fun x -> ignore (Engine.insert db c x)) (Answers.docs name);
  List.iter (fun (sparse, keys) -> match index ~sparse db c keys with () -> () | exception Refused.Refused (171, _) -> ()) indexes;
  c

let compare rows = Option.iter fail (Answers.differences rows)

(* the same documents in databases that differ in their indexes *)
let in_each kinds name topic ask =
  List.iter
    (fun (what, indexes) ->
      with_db (fun db ->
          ignore (filled db "others");
          let c = filled db name ~indexes in
          match Answers.differences (Answers.ask topic (ask (kind db) c)) with None -> () | Some why -> fail (what ^ ": " ^ why)))
    kinds

let everywhere ?(only = fun _ -> true) name fields topic ask = in_each (List.filter (fun (what, _) -> only what) (kinds fields)) name topic ask

let%test_unit "every operator between every pair of types" = everywhere "values" [ "a" ] "values" Answers.find
let%test_unit "find" = everywhere "docs" [ "age"; "name"; "tags"; "addr.city"; "emails.address"; "n" ] "find" Answers.find
let%test_unit "projections" = everywhere "docs" [ "n"; "tags"; "a.b" ] "projection" Answers.find
let%test_unit "sorting" = everywhere "lists" [ "a.b"; "a.c"; "n" ] "sort" Answers.find
let%test_unit "distinct" = everywhere "docs" [ "age"; "tags"; "a.b" ] "distinct" Answers.distinct

let%test_unit "what an index refuses" =
  with_db (fun db ->
      let n = ref 0 in
      let fresh () = incr n; Engine.collection db (Printf.sprintf "c%d" !n) in
      compare (Answers.ask "indexes" (Answers.indexes (kind db) ~fresh)))

let%test_unit "places" =
  let sphere = s "2dsphere" and plane = s "2d" in
  in_each
    [ ("without an index", []);
      ("with an index of each kind", [ (false, [ ("at", sphere) ]); (false, [ ("p", plane) ]) ]);
      ("with other fields behind", [ (false, [ ("at", sphere); ("_id", down); ("p", sphere) ]); (false, [ ("p", plane); ("_id", up) ]) ]);
      ("with other fields before", [ (false, [ ("_id", up); ("at", sphere) ]) ]) ]
    "places" "geo" Answers.find
let%test_unit "matching" = everywhere "values" [ "a" ] "matching" Answers.matching
let%test_unit "update" = with_db (fun db -> compare (Answers.ask "update" (Answers.update (kind db) (Engine.collection db "u"))))

let%test_unit "aggregate" =
  everywhere "docs" [ "age"; "name"; "tags" ] "aggregate" ~only:(fun kind -> kind = "without an index" || kind = "with an index") Answers.aggregate

let%test_unit "$out and $merge" =
  with_db (fun db ->
      let from = filled db "docs" and target = Engine.collection db "target" in
      index ~unique:true ~sparse:true db target [ ("k", up) ];
      compare (Answers.ask "output" (Answers.output (kind db) ~from ~target)))

let () = exit (run ())
