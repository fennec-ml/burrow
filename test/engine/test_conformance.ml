(* What MongoDB answered, see ../conformance, asked of the engine: with no index, and with several of each kind. *)
open Support

let kind db : Engine.collection Answers.kind =
  { find =
      (fun c (q : Backend.query) ->
        let found = Engine.find db c ~sort:q.sort ~skip:q.skip ~limit:q.limit ~fields:q.fields q.selector in
        (* counting takes other ways *)
        let counted = if q.skip = 0 && q.limit = 0 then Engine.count db c q.selector else List.length found in
        if counted <> List.length found then fail (Printf.sprintf "%s finds %d, and counts %d" (Bson.to_string q.selector) (List.length found) counted);
        found);
    insert = (fun c d -> ignore (Engine.insert db c d));
    update = (fun c ~upsert ?filters q u -> let r = Engine.update db c ~multi:false ~upsert ?filters q u in ((if r.upserted = None then r.matched else 1), r.modified));
    aggregate = (fun c stages -> Engine.aggregate db c stages);
    distinct = (fun c key selector -> Engine.distinct db c key selector);
    index = (fun c spec -> Engine.create_indexes db c [ spec ]);
    clear = (fun c -> ignore (Engine.remove db c all)) }

(* the indexes a collection can have on these fields *)
let kinds fields =
  let each f = List.map f fields in
  let others f = List.filter (fun g -> g <> f) (List.filteri (fun i _ -> i < 3) fields) in
  [ ("without an index", []);
    ("with an index", each (fun f -> (false, [ (f, up) ])));
    ("with one downwards", each (fun f -> (false, [ (f, down) ])));
    ("with a sparse one", each (fun f -> (true, [ (f, up) ])));
    ("with wide ones", each (fun f -> (false, (f, up) :: List.map (fun g -> (g, down)) (others f))));
    ("with one of every path", [ (false, [ ("$**", up) ]) ]);
    ("with those of some paths", each (fun f -> (false, [ (f ^ ".$**", down) ]))) ]

let filled ?(indexes = []) db name =
  let c = Engine.collection db name in
  List.iter (fun x -> ignore (Engine.insert db c x)) (Answers.docs name);
  List.iter (fun (sparse, keys) -> match index ~sparse db c keys with () -> () | exception Refused.Refused (171, _) -> ()) indexes;
  c

let compare rows = Option.iter fail (Answers.differences rows)

(* the same documents in databases that differ in their indexes *)
let everywhere ?(only = fun _ -> true) name fields topic ask =
  List.iter
    (fun (what, indexes) ->
      if only what then
        with_db (fun db ->
            ignore (filled db "others");
            let c = filled db name ~indexes in
            match Answers.differences (Answers.ask topic (ask (kind db) c)) with None -> () | Some why -> fail (what ^ ": " ^ why)))
    (kinds fields)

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
  let ask what ?(all = false) indexes =
    with_db (fun db ->
        let c = filled db "places" ~indexes:(List.map (fun keys -> (false, keys)) indexes) in
        (* mongod had an index of each kind when it was asked, and what is near needs one *)
        let counts (r : Answers.row) = all || r.burrow <> "refused with 291" in
        Option.iter (fun why -> fail (what ^ ": " ^ why)) (Answers.differences (List.filter counts (Answers.ask "geo" (Answers.find (kind db) c)))))
  in
  ask "without an index" [];
  ask "with an index of each kind" [ [ ("at", sphere) ]; [ ("p", plane) ] ] ~all:true;
  ask "with other fields behind" [ [ ("at", sphere); ("_id", down); ("p", sphere) ]; [ ("p", plane); ("_id", up) ] ] ~all:true;
  ask "with other fields before" [ [ ("_id", up); ("at", sphere) ] ]


let%test_unit "from near to far" =
  with_db (fun db ->
      ignore (filled db "docs");
      let c = filled db "places" ~indexes:[ (false, [ ("at", s "2dsphere") ]); (false, [ ("p", s "2d") ]) ] in
      compare (Answers.ask "nearby" (Answers.aggregate (kind db) c)))

let%test_unit "matching" = everywhere "values" [ "a"; "a.b" ] "matching" Answers.matching
let%test_unit "update" = with_db (fun db -> compare (Answers.ask "update" (Answers.update (kind db) (Engine.collection db "u"))))

let%test_unit "aggregate" =
  everywhere "docs" [ "age"; "name"; "tags" ] "aggregate" ~only:(fun kind -> kind = "without an index" || kind = "with an index") Answers.aggregate

let%test_unit "stages" =
  with_db (fun db ->
      let others = filled db "others" in
      let collection name =
        let c = Engine.collection db name in
        if Engine.count db c all = 0 then filled db name else c
      in
      compare (Answers.ask "stages" (Answers.aggregate_of (kind db) collection));
      ignore (others : Engine.collection))

let%test_unit "joins" =
  let names = List.map fst (Bson.fields (Lazy.force Answers.documents)) in
  let fields name = Option.value ~default:[] (List.assoc_opt name Answers.looked_for) in
  List.iter
    (fun (what, _) ->
      with_db (fun db ->
          let fill name = (name, filled db name ~indexes:(List.assoc what (kinds (fields name)))) in
          let all = List.map fill names in
          Option.iter (fun why -> fail (what ^ ": " ^ why)) (Answers.differences (Answers.ask "joins" (Answers.aggregate_of (kind db) (fun name -> List.assoc name all))))))
    (kinds [])

let%test_unit "$out and $merge" =
  with_db (fun db ->
      let from = filled db "docs" and target = Engine.collection db "target" in
      index ~unique:true ~sparse:true db target [ ("k", up) ];
      compare (Answers.ask "output" (Answers.output (kind db) ~from ~target)))
