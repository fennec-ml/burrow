(* What MongoDB answered, see ../conformance, asked of the engine: with no index, and with several of each kind. *)
open Support

let cases = Answers.cases
let answers = Answers.answers
let list = Answers.list
let field = Answers.field
let show = Answers.show
let answer = Answers.refused
let expected = Answers.expected
let the_ids docs = l (List.map (fun x -> field x "_id") docs)
let by_id = d [ ("_id", up) ]

(* the same documents in collections that differ in their indexes *)
let kinds fields =
  let each f = List.map f fields in
  [ ("without an index", []);
    ("with an index", each (fun f -> (false, [ (f, up) ])));
    ("with one downwards", each (fun f -> (false, [ (f, down) ])));
    ("with a sparse one", each (fun f -> (true, [ (f, up) ])));
    ("with wide ones", each (fun f -> (false, (f, up) :: List.filter_map (fun g -> if g = f then None else Some (g, down)) (List.filteri (fun i _ -> i < 3) fields)))) ]

let filled db ~name docs fields =
  List.map
    (fun (kind, indexes) ->
      let c = Engine.collection db (name ^ " " ^ kind) in
      List.iter (fun x -> ignore (Engine.insert db c x)) docs;
      List.iter (fun (sparse, keys) -> match index ~sparse db c keys with () -> () | exception Refused.Refused (171, _) -> ()) indexes;
      (kind, c))
    (kinds fields)

let everywhere what collections rows ask =
  List.iter (fun (kind, c) -> 
      let row (q, want) = { Answers.asked = show q; mongod = expected want; burrow = answer (fun () -> ask c q) } in
      Option.iter (fun why -> fail (Printf.sprintf "%s %s: %s" what kind why)) (Answers.differences (List.map row rows)))
    collections

let asked name ask =
  let row case a = { Answers.asked = show case; mongod = expected a; burrow = answer (fun () -> ask case) } in
  Option.iter fail (Answers.differences (List.map2 row (list cases name) (list answers name)))

let values = list cases "values"

let%test_unit "every operator between every pair of types" =
  with_db (fun db ->
      let docs = List.mapi (fun n v -> d [ ("_id", i n); ("a", v) ]) values @ [ d [ ("_id", i (List.length values)) ] ] in
      let collections = filled db ~name:"v" docs [ "a" ] in
      List.iter
        (function
          | Bson.String op ->
            let rows = List.map2 (fun v a -> (d [ ("a", Answers.condition op v) ], a)) values (list (field answers "matrix") op) in
            everywhere op collections rows (fun c q ->
                let found = the_ids (Engine.find db c ~sort:by_id q) in
                let n = Engine.count db c q in
                if n = List.length (Bson.get_list (d [ ("x", found) ]) "x" |> Option.get) then found else s (Printf.sprintf "counted %d" n))
          | _ -> ())
        (list cases "operators");
      (* a sparse index gives no order, and the others the same as a sort *)
      List.iter
        (fun (dir, key) ->
          everywhere "sort" collections [ (d [ ("a", dir); ("_id", up) ], field answers key) ] (fun c sort -> the_ids (Engine.find db c ~sort all)))
        [ (up, "order"); (down, "orderDown") ])

let docs = list cases "docs"

let%test_unit "find" =
  with_db (fun db ->
      let collections = filled db ~name:"f" docs [ "age"; "name"; "tags"; "addr.city"; "emails.address"; "n" ] in
      everywhere "find" collections (List.combine (list cases "find") (list answers "find")) (fun c case ->
          let sort = Option.value ~default:by_id (Bson.get case "sort") and fields = Bson.get case "fields" in
          let found = Engine.find db c ~sort ?skip:(Bson.get_int case "skip") ?limit:(Bson.get_int case "limit") ?fields (field case "q") in
          if fields = None then the_ids found else l found))

let%test_unit "update" =
  with_db (fun db ->
      let c = Engine.collection db "u" in
      asked "update" (fun case ->
          ignore (Engine.remove db c all);
          Option.iter (fun x -> ignore (Engine.insert db c (d (("_id", up) :: Bson.fields x)))) (Bson.get case "d");
          ignore (Engine.update db c ~multi:false ~upsert:(Bson.get_bool case "upsert" = Some true) ?filters:(Bson.get_list case "filters") (field case "q") (field case "u"));
          l (Engine.find db c all)))

let%test_unit "aggregate" =
  with_db (fun db ->
      let others = Engine.collection db "others" in
      List.iter (fun x -> ignore (Engine.insert db others x)) (list cases "others");
      let collections = filled db ~name:"a" docs [ "age"; "name"; "tags" ] in
      everywhere "aggregate"
        (List.filter (fun (kind, _) -> List.mem kind [ "without an index"; "with an index" ]) collections)
        (List.combine (list cases "aggregate") (list answers "aggregate"))
        (fun c stages -> l (Engine.aggregate db c (match stages with Array l -> l | _ -> assert false))))

let%test_unit "$out and $merge" =
  with_db (fun db ->
      let c = Engine.collection db "docs" and target = Engine.collection db "target" in
      List.iter (fun x -> ignore (Engine.insert db c x)) docs;
      index ~unique:true ~sparse:true db target [ ("k", up) ];
      asked "output" (fun stages ->
          ignore (Engine.remove db target all);
          List.iter (fun x -> ignore (Engine.insert db target x)) (list cases "target");
          ignore (Engine.aggregate db c (match stages with Array l -> l | _ -> assert false));
          l (Engine.find db target ~sort:by_id all)))

let () = exit (run ())
