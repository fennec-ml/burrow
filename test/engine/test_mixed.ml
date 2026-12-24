(* Orders that go down by the first fields and up by the others, or up and then down. An index that goes one way by all of them is read from one group of entries with
   the same first values to the next, and in each of them the other way around. *)
open Support

let pick l = List.nth l (Random.int (List.length l))
let n = 1500

(* so few values of each that many documents have the same ones *)
let value : string -> Bson.t = function
  | "town" -> i (Random.int 4)
  | "kind" -> pick [ i (Random.int 30); i (Random.int 3); s (pick [ "x"; "xy"; "y" ]); Null; Bson.float 2.5 ]
  | "tags" -> if Random.int 3 = 0 then l (List.init (Random.int 3) (fun _ -> i (Random.int 6))) else i (Random.int 6)
  | "at" -> i (Random.int 700)
  | _ -> i (Random.int 100)

let document k =
  let some name = if Random.int 12 = 0 then [] else [ (name, value name) ] in
  let id : Bson.t = match k mod 3 with 0 -> Int k | 1 -> String (Printf.sprintf "%04d" (k * 37 mod 5000)) | _ -> Document [ ("k", Int k) ] in
  d (("_id", id) :: List.concat_map some [ "town"; "kind"; "tags"; "at"; "open" ])

let indexes =
  [ [ ("town", up); ("kind", up); ("at", up) ]; [ ("town", down); ("kind", up); ("at", down) ]; [ ("kind", down) ]; [ ("at", up); ("kind", down) ]; [ ("tags", up); ("kind", up) ];
    [ ("town", up); ("tags", down); ("at", up) ]; [ ("$**", up) ] ]

(* the fields of one, and its name: that on all paths is one on each of them *)
let ways = List.concat_map (fun keys -> List.map (fun fields -> (fields, name_of keys)) (if List.mem_assoc "$**" keys then [ [ ("at", up) ]; [ ("kind", up) ] ] else [ keys ])) indexes

let rec split n = function x :: rest when n > 0 -> let some, rest = split (n - 1) rest in (x :: some, rest) | rest -> ([], rest)

(* What is asked of the first fields of an index, and the order of those behind them, which turns at one of them. *)
let query ids keys =
  let known, others = split (Random.int (List.length keys)) keys in
  let known = List.map (fun (name, _) -> (name, pick [ value name; d [ ("$in", l (List.init 3 (fun _ -> value name))) ] ])) known in
  let fields = others @ [ ("_id", up) ] in
  let turns = 1 + Random.int (List.length fields) and back = Random.bool () and asked = take (1 + Random.int (List.length fields)) fields in
  let sort = List.mapi (fun k (name, way) -> (name, if (way = up) = (k < turns = back) then down else up)) asked in
  let of_one (name, _) =
    let v = value name in
    pick [ [ (name, d [ (pick [ "$lt"; "$gte" ], v) ]) ]; [ (name, d [ ("$ne", v) ]) ]; [] ]
  in
  let first, way = List.hd sort in
  let beside =
    match Random.int 5 with
    | 0 -> of_one (pick others)
    | 1 -> [ ("_id", d [ (pick [ "$gt"; "$lte" ], pick ids) ]) ]
    | 2 -> [ ("open", d [ ("$lt", i (pick [ 5; 50 ])) ]) ]
    | 3 ->
      (* the next page of such a list *)
      let v = value first and beyond way = if way = up then "$gt" else "$lt" in
      let next = match List.assoc_opt "_id" sort with Some way when List.length sort = 2 -> [ d [ (first, v); ("_id", d [ (beyond way, pick ids) ]) ] ] | _ -> [] in
      [ ("$or", l (d [ (first, d [ (beyond way, v) ]) ] :: next)) ]
    | _ -> []
  in
  (known @ beside, sort)

let%test_unit "down by some fields and up by the others, through each index" =
  Random.init 12;
  let turned = ref 0 and merged = ref 0 and in_parts = ref 0 and on_a_path = ref 0 in
  with_db (fun db ->
      let c = Engine.collection db "t" in
      let docs = List.init n document in
      ignore (Engine.insert_many db c docs);
      List.iter (index db c) indexes;
      let known_ids = List.map (fun x -> Option.get (Bson.get x "_id")) docs in
      let one ?tx docs =
        let keys, name = pick ways in
        let q, sort = query known_ids keys in
        let skip = pick [ 0; 0; 0; 40 ] and limit = pick [ 1; 20; 20; 200; 0 ] and by = Query.Sorter.compile (d sort) in
        let all = drop skip (expected ~sort:(d sort) docs q) in
        let expected = if limit = 0 then all else take limit all in
        let matches = Query.Matcher.matches (Query.Matcher.compile (d q)) and keys_of docs = List.map (fun x -> List.map fst (Query.Sorter.keys by x)) docs in
        (* if the _id is not in the order, those that are equal come as they lie in the index *)
        let is_right hint how found =
          let are_right =
            if List.mem_assoc "_id" sort then ids expected = ids found
            else List.equal (List.equal Bson.equal) (keys_of expected) (keys_of found) && List.for_all matches found && List.length (List.sort_uniq compare (ids found)) = List.length found
          in
          if not are_right then
            fail
              (Printf.sprintf "%s sort %s skip %d limit %d by %s, %s: %d given, %d expected\n%s" (Bson.to_string (d q)) (Bson.to_string (d sort)) skip limit (Option.value hint ~default:"what is chosen")
                 how (List.length found) (List.length expected) (Bson.to_string (Engine.explain db ~sort:(d sort) ~limit c (d q))))
        in
        let through hint =
          let effort = Effort.make () in
          match Engine.find db ~effort ?tx ?hint ~sort:(d sort) ~skip ~limit c (d q) with
          (* one on all paths finds only what is there, and has to be asked for that *)
          | exception Refused.Refused (291, _) -> check "it is that one" (hint = Some "$**_1")
          | found ->
            is_right hint "at once" found;
            let turns (look : Effort.look) = look.matched > 0 && List.exists (fun (scan : _ Query.Plan.scan) -> scan.turns > 0) look.plan.scans in
            if List.exists turns (Effort.looks effort) then begin
              incr turned;
              if hint = Some "$**_1" then incr on_a_path;
              if List.exists (fun (look : Effort.look) -> look.plan.merged) (Effort.looks effort) then incr merged else incr in_parts;
              is_right hint "in parts" (to_its_end ?tx (Engine.cursor db ?hint c ~sort:(d sort) ~skip ~limit (d q)) (1 + Random.int 90))
            end
        in
        List.iter through [ None; Some name ]
      in
      for _ = 1 to 1000 do one docs done;
      (* what a transaction has written lies in pages of its own *)
      let tx = Engine.begin_txn db in
      Fun.protect ~finally:(fun () -> Engine.abort_txn db tx) @@ fun () ->
      let change x =
        let id = ("_id", Option.get (Bson.get x "_id")) in
        match Random.int 6 with
        | 0 -> ignore (Engine.remove db ~tx c (d [ id ])); None
        | 1 | 2 ->
          let other = d (id :: List.tl (Bson.fields (document 0))) in
          ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ id ]) other);
          Some other
        | _ -> Some x
      in
      let now = List.filter_map change docs in
      for _ = 1 to 200 do one ~tx now done);
  check (Printf.sprintf "%d in an order that turns, %d of them merged, %d in parts, %d on a path" !turned !merged !in_parts !on_a_path)
    (!turned > 400 && !merged > 90 && !in_parts > 300 && !on_a_path > 10)

(* Two indexes can be merged where they turn behind the same field, and not if one of them does not turn, or behind another one. *)
let%test_unit "the branches of an $or, each through its own index" =
  let docs = List.init 600 (fun k -> d [ ("_id", i k); ("k", i (k mod 6)); ("m", i (k * 5 mod 7)); ("a", i (k * 11 mod 9)); ("b", i (k * 7 mod 10)); ("c", i (k mod 4)) ]) in
  let ways = [ up; down ] and q = [ ("$or", l [ d [ ("k", i 3) ]; d [ ("m", i 2) ] ]) ] in
  let both f = List.iter (fun a -> List.iter (f a) ways) ways and merged = ref 0 and apart = ref 0 in
  let through first second =
    with_docs docs (fun db c ->
        let first = ("k", up) :: first and second = ("m", up) :: second in
        List.iter (index db c) [ first; second ];
        let ask sort =
          let sort = d sort in
          let what = Printf.sprintf "%s and %s, by %s" (name_of first) (name_of second) (Bson.to_string sort) in
          List.iter (fun limit -> check_docs what (expected ~sort ~limit docs q) (Engine.find db ~sort ~limit c (d q))) [ 7; 1000 ];
          match Engine.plan db ~sort ~limit:7 c (d q) with
          | Some { scans; merged = true; _ } when List.exists (fun (scan : _ Query.Plan.scan) -> scan.turns > 0) scans ->
            check what (List.for_all (fun (scan : _ Query.Plan.scan) -> scan.turns > 0) scans);
            incr merged
          | _ -> incr apart
        in
        both (fun a b -> List.iter (fun id -> ask [ ("a", a); ("b", b); ("_id", id) ]; ask [ ("a", a); ("_id", id) ]) ways))
  in
  both (fun a b ->
      both (fun x y -> through [ ("a", a); ("b", b) ] [ ("a", x); ("b", y) ]);
      through [ ("a", a) ] [ ("a", b); ("c", up) ];
      through [ ("a", a) ] [ ("a", b) ]);
  check (Printf.sprintf "%d merged that turn, %d others" !merged !apart) (!merged >= 24 && !apart > 100)
