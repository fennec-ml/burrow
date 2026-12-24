(* Where every branch of an [$or] goes through the same index, one scan finds what any of them wants, each entry once and in the order of the index. So the next
   page of a list, which programs ask for as [a < x], or [a = x and b < y], is what lies between two keys. *)
open Support

let less v = d [ ("$lt", v) ]
let more v = d [ ("$gt", v) ]
let but v = d [ ("$ne", v) ]
let either branches = ("$or", l (List.map d branches))
let one_scan (plan : _ Query.Plan.t option) = match plan with Some { scans = [ _ ]; merged = false; _ } -> true | _ -> false

let n = 6000

let message k =
  d
    ([ ("_id", i k); ("room", i (k mod 3)); ("tags", l [ i (k mod 3); i (k mod 5) ]); ("open", Bson.Bool (k mod 2 = 0)) ]
    @ if k mod 50 = 0 then [] else [ ("at", i (k / 4)) ])

let%test_unit "the next page of a list reads a page" =
  let docs = List.init n message in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("at", up) ]; [ ("at", down) ]; [ ("room", up); ("at", up) ]; [ ("room", up); ("at", down) ] ];
      let page ?(most = 21) ?(merged = false) keys sort q =
        let sort = d sort and hint = Option.map name_of keys in
        let what = Printf.sprintf "%s by %s" (Bson.to_string (d q)) (Option.value hint ~default:"what is chosen") in
        let found, read, looked_at = looking (fun effort -> Engine.find db ~effort ?hint ~sort ~limit:20 c (d q)) in
        check_docs what (expected ~sort ~limit:20 docs q) found;
        check (Printf.sprintf "%s: %d entries and %d documents" what read looked_at) (read <= most && looked_at <= 20);
        if hint = None then check (what ^ ": in one scan") (one_scan (Engine.plan db ~sort ~limit:20 c (d q)) = not merged);
        let q = d q in
        check_docs (what ^ ", in parts") (Engine.find db ?hint ~sort c q) (to_its_end (Engine.cursor db c ?hint ~sort q) 70)
      in
      let newest = [ ("at", down); ("_id", down) ] and oldest = [ ("at", up); ("_id", up) ] in
      let behind = [ [ ("at", less (i 625)) ]; [ ("at", i 625); ("_id", less (i 2502)) ] ] in
      page None newest [ either behind ];
      page None newest [ either (List.rev behind) ];
      page (Some [ ("at", up) ]) newest [ either behind ];
      (* those with the same one lie the other way around there, and each group is read to its end *)
      page (Some [ ("at", down) ]) newest [ either behind ] ~most:30;
      page None oldest [ either [ [ ("at", more (i 625)) ]; [ ("at", i 625); ("_id", more (i 2502)) ] ] ];
      (* some of them have none, which come last *)
      page None newest [ either ([ ("at", Bson.Null) ] :: behind) ];
      page None newest [ either [ [ ("at", less (i 2)) ]; [ ("at", Bson.Null) ]; [ ("at", i 2); ("_id", less (i 9)) ] ] ];
      page None oldest [ either [ [ ("at", but Null) ]; [ ("at", Null); ("_id", more (i 5800)) ] ] ];
      page None newest (("room", i 1) :: [ either behind ]);
      page None newest [ ("room", d [ ("$in", l [ i 0; i 2 ]) ]); either behind ] ~most:60 ~merged:true;
      let by_room = [ ("room", up); ("at", down); ("_id", up) ] in
      page None by_room [ either [ [ ("room", more (i 1)) ]; [ ("room", i 1); ("at", less (i 3)) ]; [ ("room", i 1); ("at", i 3); ("_id", more (i 12)) ] ] ];
      (* and some name the field once more beside it *)
      page None newest [ ("at", d [ ("$lte", i 625) ]); either [ [ ("at", less (i 625)) ]; [ ("_id", less (i 2502)) ] ] ] ~most:60 ~merged:true;
      (* the collection is in the order of the _id itself *)
      page None [ ("_id", down) ] [ either [ [ ("_id", less (i 100)) ]; [ ("_id", i 5000) ]; [ ("_id", d [ ("$gte", i 5990) ]) ] ] ])

let%test_unit "what is in an index is counted there, whatever the branches ask" =
  let docs = List.init n message in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("room", up); ("at", up) ]; [ ("at", down) ]; [ ("tags", up) ] ];
      let count ?(entries = max_int) q =
        let found, read, looked_at = looking (fun effort -> Engine.count db ~effort c (d q)) in
        let what = Bson.to_string (d q) in
        check_eq what ~show:string_of_int ~expected:(List.length (expected docs q)) ~got:found;
        check (Printf.sprintf "%s: %d entries and %d documents" what read looked_at) (looked_at = 0 && read <= entries);
        check (what ^ ": in one scan") (one_scan (Engine.plan db c (d q)));
        check_ids what (List.sort compare (ids (expected docs q))) (List.sort (fun a b -> compare (ids [ a ]) (ids [ b ])) (Engine.find db c (d q)))
      in
      count [ either [ [ ("at", less (i 20)) ]; [ ("at", more (i 1480)) ] ] ];
      count [ either [ [ ("at", less (i 20)) ]; [ ("at", less (i 10)) ]; [ ("at", d [ ("$gte", i 5); ("$lte", i 30) ]) ] ] ];
      count [ either [ [ ("room", i 1); ("at", less (i 20)) ]; [ ("room", i 2); ("at", more (i 1480)) ]; [ ("room", i 0); ("at", i 7) ] ] ];
      count [ ("room", i 1); either [ [ ("at", less (i 20)) ]; [ ("at", i 1480); ("_id", but (i 5920)) ] ] ];
      (* there are two entries of most documents, and one is in the first range and one in the second *)
      count [ either [ [ ("tags", less (i 1)) ]; [ ("tags", more (i 2)) ] ] ];
      count [ either [ [ ("tags", i 1); ("_id", less (i 3000)) ]; [ ("tags", i 4) ] ] ])

(* An index that does not have all documents is for those branches only that say of theirs that they are in it. *)
let%test_unit "each branch has to be in the index" =
  let docs = List.init 2000 message in
  let asked what q ~by indexes =
    with_docs docs (fun db c ->
        indexes db c;
        let sort = d [ ("at", down); ("_id", down) ] in
        check_docs what (expected ~sort ~limit:20 docs q) (Engine.find db ~sort ~limit:20 c (d q));
        check_eq what ~show:string_of_int ~expected:(List.length (expected docs q)) ~got:(Engine.count db c (d q));
        let is_by (scan : _ Query.Plan.scan) = match scan.source with Entries _ -> true | Records -> false in
        let found = match Engine.plan db ~sort ~limit:20 c (d q) with Some plan -> List.for_all is_by plan.scans = by | None -> false in
        check (what ^ ": by the index or not") found)
  in
  let partial db c = index ~partial:(d [ ("open", Bson.Bool true) ]) db c [ ("at", up) ] and sparse db c = index ~sparse:true db c [ ("at", up) ] in
  let is_open = ("open", Bson.Bool true) and before = ("at", less (i 60)) and same = [ ("at", i 60); ("_id", less (i 242)) ] in
  asked "all of them" [ is_open; either [ [ before ]; same ] ] partial ~by:true;
  asked "each by itself" [ either [ [ is_open; before ]; is_open :: same ] ] partial ~by:true;
  asked "only the first" [ either [ [ is_open; before ]; same ] ] partial ~by:false;
  asked "only the last" [ either [ [ before ]; is_open :: same ] ] partial ~by:false;
  asked "those that have the field" [ either [ [ before ]; same ] ] sparse ~by:true;
  asked "and those that have not" [ either [ [ before ]; [ ("at", Null) ]; same ] ] sparse ~by:false

(* One index finds what both of them want, but not in this order. There are many of the one, and those of the other can be found in the order, too. *)
let%test_unit "one scan is not taken where two of them end sooner" =
  let of_room k = if k mod 3000 = 0 then (9, "note") else ((if k < 9000 then 1 else 5), "text") in
  let docs = List.init 12_000 (fun k -> let room, kind = of_room k in d [ ("_id", i k); ("room", i room); ("kind", s kind); ("at", i k) ]) in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("room", up); ("at", up) ]; [ ("kind", up); ("at", up) ] ];
      let q = [ either [ [ ("room", i 5) ]; [ ("room", more (i 7)); ("kind", s "note") ] ] ] and sort = d [ ("at", up) ] in
      let found, read, looked_at = looking (fun effort -> Engine.find db ~effort ~sort ~limit:20 c (d q)) in
      check_docs "in order" (expected ~sort ~limit:20 docs q) found;
      check (Printf.sprintf "%d entries and %d documents" read looked_at) (read <= 60 && looked_at <= 60))

(* The one has many times and the other a single one, which counts like any other where their entries are compared. *)
let%test_unit "the next page of two lists, each through its own index" =
  let docs = List.init 12_000 (fun k -> d [ ("_id", i k); ("room", i (k mod 4)); ("kind", s (if k mod 3 = 0 then "note" else "text")); ("at", i (k / 1000)) ]) in
  with_docs docs (fun db c ->
      List.iter (index db c) [ [ ("room", up); ("at", up) ]; [ ("kind", up); ("at", up) ] ];
      let page way behind =
        let q = [ either [ [ ("room", i 1); ("at", behind (i 7)) ]; [ ("kind", s "note"); ("at", i 7); ("_id", behind (i 7600)) ] ] ] and sort = d [ ("at", way); ("_id", way) ] in
        let found, read, looked_at = looking (fun effort -> Engine.find db ~effort ~sort ~limit:20 c (d q)) in
        check_docs "in order" (expected ~sort ~limit:20 docs q) found;
        check (Printf.sprintf "%d entries and %d documents" read looked_at) (read <= 60 && looked_at <= 40);
        check "merged" (match Engine.plan db ~sort ~limit:20 c (d q) with Some { merged; scans = [ _; _ ]; _ } -> merged | _ -> false);
        check_docs "in parts" (expected ~sort docs q) (to_its_end (Engine.cursor db c ~sort (d q)) 70)
      in
      page down less;
      page up more)

let pick l = List.nth l (Random.int (List.length l))

let%test_unit "branches at random, through each index" =
  let scalar () : Bson.t = pick [ Bson.Null; i 0; i 1; i 1; i 2; i 2; i 3; Float 1.5; Float 2.; Int64 3L; s "a"; s "b"; Bool true ] in
  let ids k : Bson.t = match k mod 7 with 0 -> s (Printf.sprintf "%03d" k) | 1 -> Float (float_of_int k +. 0.5) | 2 -> d [ ("n", i k) ] | _ -> i k in
  let one_id () = let k = Random.int 300 in pick [ ids k; ids k; i k; s "1"; Bson.Decimal128 (string_of_int k) ] in
  let condition v =
    match Random.int 9 with
    | 0 | 1 | 2 -> v ()
    | 3 -> less (v ())
    | 4 -> more (v ())
    | 5 -> d [ ("$gte", v ()) ]
    | 6 -> d [ ("$gt", v ()); ("$lte", v ()) ]
    | 7 -> d [ ("$in", l (List.init (1 + Random.int 3) (fun _ -> v ()))) ]
    | _ -> but (v ())
  in
  let on = function "_id" -> ("_id", condition one_id) | field -> (field, condition scalar) in
  let fields_of names = List.filter (fun _ -> Random.int 3 > 0) names in
  let indexes = [ [ ("a", up) ]; [ ("a", up); ("b", up) ]; [ ("a", down); ("b", up) ]; [ ("b", down) ]; [ ("$**", up) ] ] in
  let in_one = ref 0 in
  let go seed ~arrays =
    Random.init seed;
    let value () = if arrays && Random.int 3 = 0 then l (List.init (Random.int 3) (fun _ -> scalar ())) else scalar () in
    let fields () = List.filter_map (fun name -> if Random.int 5 = 0 then None else Some (name, if name = "b" then scalar () else value ())) [ "a"; "b" ] in
    let docs = List.init 300 (fun k -> d (("_id", ids k) :: fields ())) in
    with_docs docs (fun db c ->
        List.iter (index db c) indexes;
        index ~sparse:true db c [ ("b", up) ];
        index ~partial:(d [ ("b", d [ ("$gte", i 1) ]) ]) db c [ ("a", up) ];
        for _ = 1 to 250 do
          let first = pick [ "a"; "a"; "b"; "_id" ] in
          let branch () = on first :: List.map on (List.filter (( <> ) first) (fields_of [ "b"; "_id" ])) in
          let most = pick [ up; down ] in
          let by = List.map (fun name -> (name, pick [ up; down; most; most; most ])) (fields_of (pick [ [ "a"; "b" ]; [ "b"; "a" ]; [ "a" ] ]) @ [ "_id" ]) in
          (* what comes behind some place in this order *)
          let rec behind before = function
            | [] -> []
            | (name, way) :: others ->
              let v = if name = "_id" then one_id () else scalar () in
              ((name, (if way = up then more else less) v) :: before) :: behind ((name, v) :: before) others
          in
          let any () = either (List.init (2 + Random.int 3) (fun _ -> branch ())) in
          let one = if Random.bool () then either (behind [] by) else any () in
          let q = match Random.int 8 with 0 -> [ ("$and", l [ d [ one ]; d [ any () ] ]) ] | 1 when first <> "b" -> [ one; on "b" ] | _ -> [ one ] in
          let sort = d by in
          let limit = pick [ None; Some 3; Some 20 ] in
          let what hint =
            Printf.sprintf "seed %d: %s sort %s limit %d by %s" seed
              (Bson.to_string (d q)) (Bson.to_string sort) (Option.value limit ~default:0) (Option.value hint ~default:"what is chosen")
          in
          let sorted = expected ~sort ?limit docs q and all = List.sort compare (List.map Bson.to_string (expected docs q)) in
          let through hint =
            check_docs (what hint) sorted (Engine.find db ?hint ~sort ?limit c (d q));
            check (what hint ^ ", in no order") (List.sort compare (List.map Bson.to_string (Engine.find db ?hint c (d q))) = all);
            check_eq (what hint ^ ", counted") ~show:string_of_int ~expected:(List.length all) ~got:(Engine.count db ?hint c (d q));
            check_docs (what hint ^ ", in parts") sorted (to_its_end (Engine.cursor db c ?hint ~sort ?limit (d q)) 7);
            match Engine.plan db ?hint ~sort ?limit c (d q) with
            | Some { scans = [ { source = Entries _; runs; _ } ]; sorted = true; _ }
              when List.exists (fun run -> List.length (Query.Plan.all_ranges run) > 1) runs -> incr in_one
            | _ -> ()
          in
          List.iter through (None :: List.filter_map (fun keys -> if keys = [ ("$**", up) ] then None else Some (Some (name_of keys))) indexes)
        done)
  in
  List.iter (fun seed -> go seed ~arrays:false) [ 1; 2 ];
  check (Printf.sprintf "%d of them in order through one index" !in_one) (!in_one > 200);
  List.iter (fun seed -> go seed ~arrays:true) [ 3; 4 ]
