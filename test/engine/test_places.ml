(* Places that are found through an index: the same as without one, and no more is read for it than there has to be. *)
open Support
open Random_places

let sphere = s "2dsphere"
let plane = s "2d"

(* the collection in memory answers without an index, and test/conformance has what MongoDB says to that *)
type both = { db : Engine.t; c : Engine.collection; plain : Minimongo.t; indexes : (string * Bson.t) list list }

let with_both docs indexes f =
  with_db (fun db ->
      let c = Engine.collection db "t" and plain = Minimongo.create () in
      let half = List.length docs / 2 in
      let insert docs = List.iter (function Ok _ -> () | Error e -> raise e) (Engine.insert_many db c docs) in
      (* some of the entries are made at once and the others one by one *)
      insert (take half docs);
      List.iter (fun (keys, partial) -> index db c ?partial keys) indexes;
      insert (drop half docs);
      List.iter (fun x -> ignore (Minimongo.insert plain x)) docs;
      f { db; c; plain; indexes = List.map fst indexes })

(* An index on a plane has all the pairs that are in a value, by whatever name. A selector does not see them all, and it counts. *)
let on_plane ~points at =
  let pair () = pair (at ()) in
  match Random.int (if points then 10 else 12) with
  | 0 -> d [ ("home", pair ()) ]
  | 1 -> l [ pair () ]
  | 2 -> let x, y = at () in d [ ("x", Bson.float x); ("y", Bson.float y) ]
  | 10 -> d [ ("home", pair ()); ("work", pair ()) ]
  | 11 -> l (some 3 pair)
  | _ -> pair ()

let documents ?at n ~points towns =
  let at = Option.value at ~default:(fun () -> somewhere towns) in
  let several f = if Random.int 6 = 0 then l (some 3 (fun () -> d [ ("p", f ()) ])) else d [ ("p", f ()) ] in
  List.init n (fun n ->
      d
        [ ("_id", i n); ("c", i (Random.int 6)); ("r", i (Random.int 100)); ("a", if points then d [ ("p", place ~points (at ())) ] else several (fun () -> place (at ())));
          ("m", on_plane ~points at); ("s", s (String.make (Random.int 300) 'x')) ])

(* what is asked beside the place *)
let beside_it () =
  match Random.int 6 with
  | 0 | 1 -> []
  | 2 -> [ ("c", i (Random.int 6)) ]
  | 3 -> [ ("c", d [ ("$in", l [ i 1; i 4; i 5 ]) ]); ("r", d [ ("$lt", i 60) ]) ]
  | 4 -> [ ("c", d [ ("$gte", i 2) ]) ]
  | _ -> [ ("r", d [ ("$gte", i 30) ]) ]

let in_index i =
  let c = ("c", up) and p = ("a.p", sphere) and m = ("m", plane) in
  List.nth
    [ [ ([ p ], None); ([ m ], None) ]; [ ([ c; p ], None); ([ m; c ], None); ([ m ], None); ([ p ], None) ]; [ ([ p; ("c", down); ("r", up) ], None); ([ m; ("r", down) ], None) ];
      [ ([ ("s", up); p ], None); ([ p ], None); ([ m ], None) ]; [ ([ c; ("r", up); p ], None); ([ ("r", down); c; p ], None); ([ m; c; ("r", up) ], None) ] ]
    i

let each_kind f =
  List.iter
    (fun (kind, points) ->
      Random.init (kind + if points then 10 else 20);
      let towns = towns 8 in
      with_both (documents 400 ~points towns) (in_index kind) (f towns))
    (List.concat_map (fun kind -> [ (kind, true); (kind, false) ]) [ 0; 1; 2; 3; 4 ])

(* each index is insisted on as well, for the one that is chosen can hide what another does wrong *)
let compare_areas times towns { db; c; plain; indexes } =
  for _ = 1 to times do
    let at = somewhere towns in
    let ((place, _) as where) = if Random.bool () then ("a.p", on_earth at) else ("m", on_map_only at) in
    let q = d (beside_it () @ [ where ]) in
    let expected = List.sort compare (ids (Minimongo.fetch (Minimongo.find plain ~selector:q ()))) in
    let through hint =
      let what = Printf.sprintf "%s by %s" (Bson.to_string q) (Option.value hint ~default:"what is chosen") in
      check_eq what ~show:(String.concat ",") ~expected ~got:(List.sort compare (ids (Engine.find db ?hint c q)));
      check_eq ("how many: " ^ what) ~show:string_of_int ~expected:(List.length expected) ~got:(Engine.count db ?hint c q)
    in
    through None;
    List.iter (fun keys -> if List.mem_assoc place keys then through (Some (name_of keys))) indexes
  done

let%test_unit "what is in an area" = each_kind (compare_areas 80)

let%test_unit "what has moved is where it is now" =
  each_kind (fun towns ({ db; c; plain; _ } as both) ->
      let elsewhere () = place (somewhere towns) in
      let change () =
        match Random.int 5 with
        | 0 -> d [ ("$unset", d [ ("a", i 1) ]) ]
        | 1 -> set [ ("a", l (some 3 (fun () -> d [ ("p", elsewhere ()) ]))) ]
        | 2 -> set [ ("a", d [ ("p", elsewhere ()) ]) ]
        | _ -> set [ ("m", pair (somewhere towns)); ("c", i (Random.int 6)) ]
      in
      for _ = 1 to 300 do
        let one = d [ ("_id", i (Random.int 400)) ] in
        if Random.int 6 = 0 then (ignore (Engine.remove db c one); ignore (Minimongo.remove plain one))
        else
          let change = change () in
          ignore (Engine.update db c ~multi:false ~upsert:false one change);
          ignore (Minimongo.update plain one change)
      done;
      let found = Engine.check db c in
      check "the indexes are whole" (Check.is_sound found && List.length found.indexes > 1);
      compare_areas 20 towns both)

(* ---- in parts and in order ----------------------------------------------------------------------------- *)

(* One town, and areas that have a good part of it, so that some ranges of an index are inside of them and those between at their borders. Fields can be
   before the place in an index, or behind it. *)
let in_a_town f =
  let c = ("c", up) and r = ("r", up) and p = ("a.p", sphere) and m = ("m", plane) in
  let indexes = [ [ [ c; p ]; [ m; c ] ]; [ [ p; ("c", down) ]; [ m ] ]; [ [ ("c", down); r; p ]; [ m; r; c ] ] ] in
  List.iteri
    (fun kind indexes ->
      List.iter
        (fun points ->
          Random.init (kind + if points then 30 else 40);
          let town = beside (0., 0.) 40. in
          with_both (documents 1500 ~points ~at:(fun () -> beside town 1.) [ town ]) (List.map (fun keys -> (keys, None)) indexes) (f town))
        [ true; false ])
    indexes

let of_areas town =
  let area () =
    let at = beside town 0.5 and far = between 0.2 1. in
    if Random.bool () then ("a.p", on_earth ~far at) else ("m", on_map_only ~far at)
  in
  let beside_it () =
    match Random.int 7 with
    | 0 -> []
    | 1 -> [ ("c", i (Random.int 6)) ]
    | 2 -> [ ("c", d [ ("$gte", i 2) ]) ]
    | 3 -> [ ("c", i (Random.int 6)); ("r", d [ ("$in", l [ i 3; i 30; i 31; i 60; i 70 ]) ]) ]
    | 4 -> [ ("c", d [ ("$in", l [ i 1; i 4; i 5 ]) ]); ("r", d [ ("$lt", i 60) ]) ]
    | _ -> [ ("c", d [ ("$in", l [ i (Random.int 3); i (3 + Random.int 3) ]) ]) ]
  in
  match Random.int 6 with
  | 0 -> d (beside_it () @ [ ("$and", l [ d [ area () ]; d [ area () ] ]) ])
  | 1 | 2 -> d [ ("$or", l (List.init 2 (fun _ -> d (beside_it () @ [ area () ])))) ]
  | _ -> d (beside_it () @ [ area () ])

let orders = [ []; [ ("c", up) ]; [ ("c", down) ]; [ ("c", up) ]; [ ("c", down) ]; [ ("c", up); ("r", up) ]; [ ("c", down); ("r", up) ]; [ ("r", down) ] ]
let field name x = Bson.to_string (Option.get (Bson.get x name))
let by order docs = List.map (fun x -> String.concat " " (List.map (fun (name, _) -> field name x) order)) docs
let show = String.concat ","

let%test_unit "what is in an area, in parts and in an order" =
  in_a_town (fun town { db; c; plain; _ } ->
      let indexed = Minimongo.create () in
      List.iter (fun x -> ignore (Minimongo.insert indexed x)) (Minimongo.fetch (Minimongo.find plain ()));
      List.iter
        (fun (spec : Query.Key.spec) -> if spec.name <> "_id_" then Minimongo.ensure_index indexed ~name:spec.name ~keys:spec.keys ~unique:false ~sparse:false)
        (Engine.indexes c);
      for _ = 1 to 40 do
        let q = of_areas town and order = one_of orders and skip = one_of [ 0; 0; 0; 7 ] and limit = one_of [ 0; 0; 0; 50 ] and size = one_of [ 1; 2; 10; 101; 1000 ] in
        let what = Printf.sprintf "%s by %s, skip %d, limit %d, %d at a time" (Bson.to_string q) (Bson.to_string (d order)) skip limit size in
        let all = Minimongo.fetch (Minimongo.find plain ~selector:q ~sort:(d order) ()) in
        let expected = drop skip all in
        let expected = if limit > 0 then take limit expected else expected in
        let got = to_its_end (Engine.cursor db c q ~sort:(d order) ~skip ~limit) size in
        (* which of those that are equal in the order come first is nobody's promise *)
        if skip = 0 && limit = 0 then check_eq what ~show ~expected:(List.sort compare (ids all)) ~got:(List.sort compare (ids got))
        else begin
          check_eq (what ^ ": how many") ~show:string_of_int ~expected:(List.length expected) ~got:(List.length (List.sort_uniq compare (ids got)));
          check (what ^ ": they are some of all") (List.for_all (fun id -> List.mem id (ids all)) (ids got))
        end;
        if order <> [] then check_eq (what ^ ": the order") ~show ~expected:(by order expected) ~got:(by order got);
        check_ids (what ^ ": in memory, with the same indexes") (ids expected) (Minimongo.fetch (Minimongo.find indexed ~selector:q ~sort:(d order) ~skip ~limit ()));
        check_eq (what ^ ": the values of a field") ~show ~expected:(List.sort_uniq compare (List.map (field "c") all))
          ~got:(List.sort compare (List.map Bson.to_string (Engine.distinct db c "c" q)))
      done)

(* Between two values the index is read one way, and in each of them the other way. Of some ranges it is known that all of them are inside of the area. *)
let%test_unit "what is in an area, down by one field and up by another" =
  Random.init 50;
  let town = beside (0., 0.) 40. and turning = ref 0 in
  let docs = documents 3000 ~points:true ~at:(fun () -> beside town 0.3) [ town ] in
  with_both docs [ ([ ("c", up); ("r", up); ("a.p", sphere) ], None) ] (fun { db; c; plain; _ } ->
      for _ = 1 to 60 do
        let some n most = d [ ("$in", l (List.init n (fun _ -> i (Random.int most)))) ] in
        let q = d [ ("c", some 3 6); ("r", some 30 100); ("a.p", on_earth ~far:(between 0.2 0.6) (beside town 0.2)) ] in
        let way = one_of [ up; down ] in
        let order = [ ("c", way); ("r", if way = up then down else up) ] and limit = one_of [ 0; 0; 20 ] and size = one_of [ 3; 40; 1000 ] in
        let what = Printf.sprintf "%s by %s, limit %d, %d at a time" (Bson.to_string q) (Bson.to_string (d order)) limit size in
        let all = Minimongo.fetch (Minimongo.find plain ~selector:q ~sort:(d order) ()) in
        let expected = if limit > 0 then take limit all else all in
        let hint = "c_1_r_1_a.p_" ^ Bson.to_string sphere in
        let check_these how got =
          check_eq (what ^ how) ~show ~expected:(by order expected) ~got:(by order got);
          let some_of_all = List.sort_uniq compare (List.filter (fun id -> List.mem id (ids all)) (ids got)) in
          check_eq (what ^ how ^ ": each once") ~show:string_of_int ~expected:(List.length expected) ~got:(List.length some_of_all)
        in
        check_these "" (Engine.find db c ~hint q ~sort:(d order) ~limit);
        check_these ", in parts" (to_its_end (Engine.cursor db c ~hint q ~sort:(d order) ~limit) size);
        match Engine.plan db c q ~sort:(d order) ~limit:20 with
        | Some { Query.Plan.scans = [ scan ]; _ } when scan.turns > 0 && List.exists (fun (r : Query.Plan.run) -> List.exists snd r.ranges) scan.runs -> incr turning
        | _ -> ()
      done);
  check (Printf.sprintf "%d that turn, with ranges inside of the area" !turning) (!turning > 30)

let%test_unit "what is in an area, in parts, while some of it goes away" =
  in_a_town (fun town { db; c; plain; _ } ->
      for _ = 1 to 25 do
        let q = of_areas town and order = one_of orders and size = one_of [ 1; 2; 10; 101 ] in
        let all = Minimongo.fetch (Minimongo.find plain ~selector:q ()) in
        let cursor = Engine.cursor db c q ~sort:(d order) in
        let rec go given gone =
          if Engine.at_end cursor then (List.concat (List.rev given), gone)
          else
            let part = Engine.next cursor size in
            (* the last one, behind which it goes on, and another one that was given or is still to come *)
            let away = (match List.rev part with last :: _ when Random.bool () -> [ last ] | _ -> []) @ if all <> [] && Random.int 4 = 0 then [ one_of all ] else [] in
            List.iter (fun x -> ignore (Engine.remove db c (d [ ("_id", Option.get (Bson.get x "_id")) ]))) away;
            go (part :: given) (away @ gone)
        in
        let given, gone = go [] [] in
        let what = Printf.sprintf "%s by %s, %d at a time" (Bson.to_string q) (Bson.to_string (d order)) size in
        check (what ^ ": none of them twice") (List.length (List.sort_uniq compare (ids given)) = List.length given);
        let left docs = List.sort compare (List.filter (fun id -> not (List.mem id (ids gone))) (ids docs)) in
        check_eq (what ^ ": all that were there all the time") ~show ~expected:(left all) ~got:(left given);
        List.iter (fun x -> ignore (Engine.insert db c x)) (List.sort_uniq (fun a b -> compare (ids [ a ]) (ids [ b ])) gone)
      done)

(* those that are as far away as another come in any order *)
let distances selector docs = List.map (Query.Matcher.distance (Option.get (Query.Matcher.near (Query.Matcher.compile selector)))) docs
let as_far a b = List.equal (fun a b -> Float.abs (a -. b) <= 1e-9 *. Float.max 1. (Float.abs a)) a b

let%test_unit "what is near, whole and in parts" =
  each_kind (fun towns { db; c; plain; _ } ->
      for _ = 1 to 60 do
        let at = somewhere towns in
        let near = match Random.int 4 with 0 -> ("a.p", near at) | 1 -> ("a.p", near_on_sphere at) | 2 -> ("m", near_on_sphere at) | _ -> ("m", near_on_map at) in
        let q = d (beside_it () @ [ near ]) in
        match Engine.find db c q with
        (* an index with something before the place needs a condition for it *)
        | exception Refused.Refused (291, _) -> ()
        | found ->
          let far = distances q in
          let same what expected got = check_eq (what ^ ": " ^ Bson.to_string q) ~show:show_docs ~equal:(fun a b -> as_far (far a) (far b)) ~expected ~got in
          let expected = Minimongo.fetch (Minimongo.find plain ~selector:q ()) in
          same "all of them" expected found;
          let few = 1 + Random.int 20 and skip = Random.int 10 in
          same "some of them" (take few (drop skip expected)) (Engine.find db c q ~skip ~limit:few);
          let cursor = Engine.cursor db c q ~skip ~limit:(5 * few) in
          let rec parts found = if Engine.at_end cursor then List.concat (List.rev found) else parts (Engine.next cursor few :: found) in
          let got = parts [] in
          same "in parts" (take (5 * few) (drop skip expected)) got;
          check "none of them twice" (List.length (List.sort_uniq compare (ids got)) = List.length got)
      done)

let meta name = d [ ("$meta", s name) ]
let far_and_where = d [ ("far", meta "geoNearDistance"); ("where", meta "geoNearPoint"); ("r", i 1) ]

let%test_unit "how far each is and where, in any order, whole and in parts" =
  each_kind (fun towns { db; c; plain; _ } ->
      for _ = 1 to 60 do
        let at = somewhere towns and fields = far_and_where in
        let near = one_of [ ("a.p", near at); ("a.p", near_on_sphere at); ("m", near_on_sphere at); ("m", near_on_map at) ] in
        let q = d (beside_it () @ [ near ]) and by_far = ("x", meta "geoNearDistance") in
        let sort = d (one_of [ [ by_far; ("_id", up) ]; [ ("c", up); by_far; ("_id", down) ]; [ ("r", down); ("_id", up) ] ]) in
        let same what expected got = check_eq (Printf.sprintf "%s: %s by %s" what (Bson.to_string q) (Bson.to_string sort)) ~show:show_docs ~expected ~got in
        match Engine.find db c q ~fields with
        | exception Refused.Refused (291, _) -> ()
        | found ->
          let far x = Option.get (Option.bind (Bson.get x "far") Bson.as_float) in
          let itself x = List.hd (Minimongo.fetch (Minimongo.find plain ~selector:(d [ ("_id", Option.get (Bson.get x "_id")) ]) ())) in
          let all = List.map far found in
          check "as far as it is, from near to far" (all = distances q (List.map itself found) && all = List.sort Float.compare all);
          let sorted = Minimongo.fetch (Minimongo.find plain ~selector:q ~sort ~fields ()) in
          let few = 1 + Random.int 20 and skip = Random.int 10 in
          same "all of them" sorted (Engine.find db c q ~sort ~fields);
          same "some of them" (take few (drop skip sorted)) (Engine.find db c q ~sort ~fields ~skip ~limit:few);
          let cursor = Engine.cursor db c q ~sort ~fields ~skip in
          let rec parts found = if Engine.at_end cursor then List.concat (List.rev found) else parts (Engine.next cursor few :: found) in
          same "in parts" (drop skip sorted) (parts [])
      done)

let%test_unit "whoever changes a document hears how far it was, and whoever watches it how far it is" =
  let at n = pair (float_of_int n, 0.) and near = d [ ("p", d [ ("$near", pair (0., 0.)) ]) ] in
  let fields = d [ ("_id", i 1); ("far", meta "geoNearDistance") ] in
  let docs = List.init 4 (fun n -> d [ ("_id", i n); ("p", at (n + 1)) ]) and moved = set [ ("p", at 9) ] in
  let is what expected got = check_eq what ~show:(String.concat " | ") ~expected ~got in
  let plain = Minimongo.create () in
  List.iter (fun x -> ignore (Minimongo.insert plain x)) docs;
  let changed ~after = Memory.find_and_update ~fields ~after ~sort:(d [ ("x", meta "geoNearDistance") ]) plain near moved in
  is "as it was" [ "{_id: 3, far: 4}" ] (List.map Bson.to_string (Option.to_list (changed ~after:false)));
  is "as it is" [ "{_id: 3, far: 9}" ] (List.map Bson.to_string (Option.to_list (changed ~after:true)));
  with_docs docs (fun db c ->
      index db c [ ("p", plane) ];
      let heard = ref [] in
      let hear fmt = Printf.ksprintf (fun e -> heard := e :: !heard) fmt in
      let tell =
        Observer.by_fields
          ~added:(fun id f -> hear "+%s %s" id (Bson.to_string f))
          ~changed:(fun id f _ -> hear "~%s %s" id (Bson.to_string f))
          ~removed:(fun id -> hear "-%s" id)
      in
      let stop = Engine.observe db c (Backend.query ~selector:near ~fields ~limit:2 ()) tell in
      ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 1) ]) (set [ ("p", at 1) ]));
      ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", i 0) ]) moved);
      is "each move" [ "+0 {far: 1}"; "+1 {far: 2}"; "~1 {far: 1}"; "-0"; "+2 {far: 3}" ] (List.rev !heard);
      stop ())

let%test_unit "what has the same distance, in parts" =
  let at = (7.1, 50.7) in
  with_docs (List.init 300 (fun n -> d [ ("_id", i (n * 7 mod 300)); ("p", point at); ("n", i n) ])) (fun db c ->
      index db c [ ("p", sphere) ];
      let parts q =
        let cursor = Engine.cursor db c (d q) in
        let rec go found = if Engine.at_end cursor then List.concat (List.rev found) else go (ids (Engine.next cursor 11) :: found) in
        go []
      in
      let near = ("p", d [ ("$near", point at) ]) in
      check_eq "each of them once" ~show:(String.concat ",") ~expected:(List.init 300 string_of_int) ~got:(parts [ near ]);
      check_eq "and with a condition" ~show:(String.concat ",") ~expected:(List.init 150 (fun n -> string_of_int n))
        ~got:(parts [ near; ("_id", d [ ("$lt", i 150) ]) ]))

(* ten thousand places in a town of some kilometres, the same every time *)
let in_town f =
  Random.init 7;
  let docs = List.init 10_000 (fun n -> d [ ("_id", i n); ("c", i (n mod 10)); ("p", point (beside (7.1, 50.7) 0.05)); ("open", Bson.Bool (n mod 3 = 0)) ]) in
  with_docs docs (fun db c ->
      index db c [ ("p", sphere) ];
      index db c [ ("c", up); ("p", sphere) ];
      f db c)

let near_town = ("p", d [ ("$near", point (7.1, 50.7)) ])
let within km = ("p", of_ "$geoWithin" "$centerSphere" (l [ pair (7.1, 50.7); Bson.float (km /. 6378.1) ]))

let%test_unit "no more is read than there has to be" =
  in_town (fun db c ->
      let read what ~keys ~documents ask =
        let effort = Effort.make () in
        ask effort;
        check (Printf.sprintf "%s: %d keys, %d documents" what (Effort.keys effort) (Effort.documents effort))
          (Effort.keys effort <= keys && Effort.documents effort <= documents)
      in
      let find ?skip ?limit q effort = ignore (Engine.find db c (d q) ~effort ?skip ?limit) in
      read "the nearest" ~keys:200 ~documents:20 (find ~limit:20 [ near_town ]);
      read "of a category" ~keys:120 ~documents:20 (find ~limit:20 [ ("c", i 3); near_town ]);
      read "that are open" ~keys:300 ~documents:70 (find ~limit:20 [ ("open", Bson.Bool true); near_town ]);
      read "behind a hundred" ~keys:400 ~documents:120 (find ~skip:100 ~limit:20 [ near_town ]);
      read "a page behind a hundred" ~keys:400 ~documents:30 (fun effort ->
          let cursor = Engine.cursor db c (d [ near_town ]) in
          ignore (Engine.next cursor 100);
          ignore (Engine.next ~effort cursor 20));
      read "in a circle" ~keys:250 ~documents:100 (find [ within 0.5 ]);
      read "how many are in a circle" ~keys:250 ~documents:0 (fun effort -> ignore (Engine.count db c (d [ within 0.5 ]) ~effort)))

(* three are in the same place each time *)
let%test_unit "a page of $geoNear begins where the last one has ended" =
  Random.init 8;
  let spots = Array.init 1000 (fun _ -> point (beside (7.1, 50.7) 0.05)) in
  with_docs (List.init 3000 (fun n -> d [ ("_id", i (n * 7 mod 3000)); ("p", spots.(n mod 1000)) ])) (fun db c ->
      index db c [ ("p", sphere) ];
      let near = d [ ("$geoNear", d [ ("near", point (7.1, 50.7)); ("distanceField", s "far"); ("distanceMultiplier", Float 0.001) ]) ] in
      let page ?effort ?(behind = []) n = Engine.aggregate db c ?effort ((near :: behind) @ [ d [ ("$sort", d [ ("far", up); ("_id", up) ]) ]; d [ ("$limit", i n) ] ]) in
      let next last =
        let far = Option.get (Bson.get last "far") and id = Option.get (Bson.get last "_id") in
        let behind = d [ ("$or", l [ d [ ("far", d [ ("$gt", far) ]) ]; d [ ("far", far); ("_id", d [ ("$gt", id) ]) ] ]) ] in
        let effort = Effort.make () in
        let found = page ~effort ~behind:[ d [ ("$match", behind) ] ] 20 in
        check (Printf.sprintf "%d keys, %d documents" (Effort.keys effort) (Effort.documents effort)) (Effort.keys effort <= 1000 && Effort.documents effort <= 60);
        found
      in
      let rec pages n found = if n = 0 then List.concat (List.rev found) else pages (n - 1) (next (List.nth (List.hd found) 19) :: found) in
      check_ids "all pages" (ids (page 1000)) (pages 49 [ page 20 ]))

let%test_unit "those that are equally far away come in the order of the collation" =
  let names = [ "Zoo"; "bar"; "Cafe"; "Table 10"; "apple"; "Table 9" ] in
  let here = point (7.1, 50.7) in
  with_docs (List.map (fun name -> d [ ("_id", s name); ("p", here) ]) names) (fun db c ->
      index db c [ ("p", sphere) ];
      let near = d [ ("$geoNear", d [ ("near", here); ("distanceField", s "far") ]) ] in
      let first ?vars () = Engine.aggregate db c ?vars [ near; d [ ("$sort", d [ ("far", up); ("_id", up) ]) ]; d [ ("$limit", i 5) ] ] in
      let named = List.map (fun name -> Bson.to_string (s name)) in
      check_ids "by the bytes" (named [ "Cafe"; "Table 10"; "Table 9"; "Zoo"; "apple" ]) (first ());
      let collation = d [ ("locale", s "en"); ("strength", i 2); ("numericOrdering", Bool true) ] in
      check_ids "as the collation has it" (named [ "apple"; "bar"; "Cafe"; "Table 9"; "Table 10" ]) (first ~vars:(Query.Vars.make ~collation []) ()))

let%test_unit "between two parts others can write" =
  in_town (fun db c ->
      let q = d [ near_town ] in
      let cursor = Engine.cursor db c q in
      let first = Engine.next cursor 50 in
      let id x = Option.get (Bson.get x "_id") in
      let expected = ids (drop 50 (Engine.find db c q ~limit:150)) in
      let move x at = ignore (Engine.update db c ~multi:false ~upsert:false (d [ ("_id", id x) ]) (set [ ("p", point at) ])) in
      (* one of those that were given goes away, and one that is far away comes to where the cursor has been *)
      ignore (Engine.remove db c (d [ ("_id", id (List.nth first 49)) ]));
      move (List.nth (Engine.find db c q) 5000) (7.1, 50.7);
      check_ids "the others come as if nothing had been" expected (Engine.next cursor 100);
      (* there are none of the others, in the place of which one could go on *)
      Engine.drop_index db c ~name:{|p_"2dsphere"|};
      Engine.drop_index db c ~name:{|c_1_p_"2dsphere"|};
      refused 175 (fun () -> Engine.next cursor 10))

let%test_unit "a partial one, one of two, and one that is unique" =
  let at = List.init 200 (fun n -> (7. +. (0.001 *. float_of_int n), 50.)) in
  with_docs (List.mapi (fun n at -> d [ ("_id", i n); ("c", i (n mod 4)); ("p", point at) ]) at) (fun db c ->
      let near = ("p", d [ ("$near", point (7., 50.)) ]) in
      index db c [ ("p", sphere) ] ~partial:(d [ ("c", i 1) ]);
      refused 291 (fun () -> Engine.find db c (d [ near ]));
      check_ids "by the partial one" [ "1"; "5"; "9" ] (Engine.find db c (d [ ("c", i 1); near ]) ~limit:3);
      index db c [ ("p", sphere) ];
      index db c [ ("c", up); ("p", sphere) ];
      List.iter
        (fun hint -> check_ids hint [ "2"; "6"; "10" ] (Engine.find db c (d [ ("c", i 2); near ]) ~hint ~limit:3))
        [ {|p_"2dsphere"|}; {|c_1_p_"2dsphere"|} ];
      refused 291 (fun () -> Engine.find db c (d [ near ]) ~hint:"_id_");
      let nowhere = Engine.collection db "nowhere" in
      check_ids "nothing is where there is no collection" [] (Engine.find db nowhere (d [ near ]));
      refused 26 (fun () -> Engine.aggregate db nowhere [ d [ ("$geoNear", d [ ("near", point (7., 50.)); ("key", s "p") ]) ] ]);
      refused 291 (fun () -> Engine.update db nowhere ~multi:false ~upsert:true (d [ near ]) (set [ ("a", i 1) ]));
      let unique = Engine.collection db "u" in
      index db unique [ ("p", sphere) ] ~unique:true;
      ignore (Engine.insert db unique (d [ ("p", point (7., 50.)) ]));
      refused 11000 (fun () -> Engine.insert db unique (d [ ("p", pair (7., 50.)) ]));
      ignore (Engine.insert db unique (d [ ("p", point (7., 50.0001)) ])))

let%test_unit "an index with two fields before the place is one for whoever asks for the first" =
  with_docs (List.init 30 (fun n -> d [ ("_id", i n); ("a", i (n mod 3)); ("b", i (n mod 5)); ("p", point (float_of_int n, 0.)) ])) (fun db c ->
      index db c [ ("a", up); ("b", up); ("p", sphere) ];
      let nearest beside = Engine.find db c (d (beside @ [ ("p", d [ ("$near", point (0., 0.)) ]) ])) ~limit:4 in
      check_ids "one value" [ "1"; "4"; "7"; "10" ] (nearest [ ("a", i 1) ]);
      check_ids "from one on" [ "1"; "2"; "4"; "5" ] (nearest [ ("a", d [ ("$gte", i 1) ]) ]);
      check_ids "both" [ "1"; "16" ] (nearest [ ("a", i 1); ("b", i 1) ]);
      refused 291 (fun () -> nearest [ ("b", i 1) ]);
      refused 291 (fun () -> nearest []))

let%test_unit "what is nearest is changed, and a place has to be one" =
  let at n = point (7. +. (0.001 *. float_of_int n), 50.) in
  with_docs (List.init 50 (fun n -> d [ ("_id", i n); ("p", at n) ])) (fun db c ->
      index db c [ ("p", sphere) ];
      let near = d [ ("p", d [ ("$near", at 20) ]) ] and seen = set [ ("seen", Bson.Bool true) ] in
      ignore (Engine.update db c ~multi:false ~upsert:false near seen);
      check_ids "the nearest is updated" [ "20" ] (Engine.find db c (d [ ("seen", Bson.Bool true) ]));
      let before, _, _ = Engine.find_and_modify db c near `Remove in
      check_ids "and taken" [ "20" ] (Option.to_list before);
      let close = d [ ("p", d [ ("$near", d [ ("$geometry", at 20); ("$maxDistance", i 200) ]) ]) ] in
      check_eq "all that are close" ~show:string_of_int ~expected:4 ~got:(Engine.remove db c close);
      check_ids "the next are farther" [ "17"; "23" ] (List.sort compare (Engine.find db c near ~limit:2));
      refused 16755 (fun () -> Engine.update db c ~multi:true ~upsert:false all (set [ ("p", point (200., 0.)) ]));
      refused 16755 (fun () -> Engine.insert db c (d [ ("p", s "here") ]));
      check_eq "nothing has changed" ~show:string_of_int ~expected:45 ~got:(List.length (Engine.find db c near)))

let%test_unit "from where one can look for what is near" =
  with_docs [ d [ ("_id", i 1); ("p", pair (3., 0.)) ] ] (fun db c ->
      let near name x = Engine.find db c (d [ ("p", d [ (name, pair (x, 0.)) ]) ]) in
      let options = [ ("min", i (-10)); ("max", i 10) ] in
      Engine.ensure_index db c ~name:"p" ~keys:(d [ ("p", plane) ]) ~options ~unique:false ~sparse:false;
      List.iter
        (fun name ->
          check_ids "from the border of the map" [ "1" ] (near name 10.);
          refused 16433 (fun () -> near name (-10.1)))
        [ "$near"; "$nearSphere" ];
      refused 2 (fun () -> Engine.find db c (d [ ("p", d [ ("$near", pair (1., 0.)) ]) ]) ~sort:(d [ ("$natural", i 1) ])))

let%test_unit "many are moved farther away, each once" =
  let at n = point (7. +. (0.001 *. float_of_int n), 50.) in
  with_docs (List.init 600 (fun n -> d [ ("_id", i n); ("p", at n) ])) (fun db c ->
      index db c [ ("p", sphere) ];
      let away = d [ ("$inc", d [ ("p.coordinates.0", Bson.Float 1.); ("moved", i 1) ]) ] in
      let r = Engine.update db c ~multi:true ~upsert:false (d [ ("p", d [ ("$near", at 0) ]) ]) away in
      check_eq "all of them" ~show:string_of_int ~expected:600 ~got:r.modified;
      check_eq "once" ~show:string_of_int ~expected:600 ~got:(Engine.count db c (d [ ("moved", i 1) ])))
