(* The first few of many, or all of them, in another order than an index has them. Its entries can say what comes first, or a part of that, and whatever they do not
   say a document has to. Through every index they are the same ones in the same order, and few documents are looked at for them. *)
open Support

let pick l = List.nth l (Random.int (List.length l))
let n = 1200

(* so that a key is cut *)
let long = String.make 1390 'l'

let word () : Bson.t =
  match Random.int 12 with
  | 0 -> Null
  | 1 -> Float (pick [ 2.; 2.5; nan ])
  | 2 -> Int64 (pick [ 2L; 4_000_000_000L ])
  | 3 -> Bool (Random.bool ())
  | 4 -> String (long ^ pick [ "a"; "b"; "c" ])
  | 5 | 6 | 7 -> String (pick [ "x"; "X"; "xy"; "y"; "a long one that begins like others, 1"; "a long one that begins like others, 2" ])
  | _ -> Int (Random.int 40)

let new_id kind k : Bson.t =
  match kind with
  | `Mixed -> pick [ Bson.Int k; Float (float_of_int k +. 0.5); String (Printf.sprintf "%d%s" k (String.make (pick [ 3; 60; 600 ]) 'i')); Document [ ("k", Int k) ] ]
  | `Short -> pick [ Bson.Int k; Int64 (Int64.of_int k); Float (float_of_int k); Decimal128 (string_of_int k ^ ".25"); String (Printf.sprintf "%d%s" k (String.make (k mod 70) 'i')); Document [ ("k", Int k) ] ]
  | `Texts -> String (Printf.sprintf "%08x" (k * 7919 * 104_729 land 0xffffffff))
  | `Numbers -> Int k

(* [town] and [stars] are always there, [word] is anything, or missing, and [tags] is an array now and then. No index has [open]. *)
let document kind k =
  let some name v = if Random.int 10 = 0 then [] else [ (name, v) ] in
  d
    ([ ("_id", new_id kind k); ("town", i (Random.int 6)); ("stars", Bson.Float (float_of_int (Random.int 50) /. 10.)) ]
     @ some "word" (word ())
     @ some "at" (d [ ("day", i (k / 9)); ("hour", i (Random.int 24)) ])
     @ [ ("tags", if Random.int 3 = 0 then l (List.init (Random.int 3) (fun _ -> i (Random.int 9))) else i (Random.int 9)); ("open", i (Random.int 100)) ])

let indexes =
  [ [ ("town", up); ("stars", up); ("word", down) ]; [ ("town", down); ("word", up) ]; [ ("stars", down) ]; [ ("at.day", up); ("at.hour", down); ("stars", up) ];
    [ ("tags", up); ("stars", down); ("town", up) ]; [ ("word", up); ("_id", down) ]; [ ("open", up); ("tags", up); ("at.hour", up) ] ]

let query ids =
  let id () = pick ids and town () = i (Random.int 6) in
  let condition = function
    | "town" -> pick [ town (); town (); d [ ("$in", l [ town (); town () ]) ]; d [ ("$gte", town ()) ] ]
    | "stars" -> d (pick [ [ ("$gt", Bson.float 2.) ]; [ ("$lt", Bson.float 4.5) ]; [ ("$gte", Bson.float 1.); ("$lt", Bson.float 1.5) ] ])
    | "word" ->
      let long = d [ ("$gt", s (long ^ "b")) ] in
      pick [ d [ ("$gt", i 3) ]; d [ ("$ne", s "x") ]; d [ ("$regex", s "^x") ]; d [ ("$exists", Bson.bool true) ]; long; d [ ("$not", long) ]; d [ ("$not", long) ] ]
    | "at.day" -> d [ ("$lt", i (Random.int (n / 9))) ]
    | "tags" -> pick [ i (Random.int 9); d [ ("$lt", i 3) ] ]
    | "_id" ->
      let among () = l (List.init (1 + Random.int 40) (fun _ -> id ())) in
      d (pick [ [ ("$gt", id ()) ]; [ ("$lte", id ()) ]; [ ("$gte", id ()); ("$lt", id ()) ]; [ ("$ne", id ()) ]; [ ("$nin", among ()) ]; [ ("$in", among ()) ]; [ ("$gt", id ()); ("$ne", id ()) ] ])
    | _ -> d [ pick [ ("$lt", i (pick [ 1; 10; 50; 90 ])); ("$mod", l [ i 7; i 3 ]) ] ]
  in
  (* this is not asked where the entries lie *)
  let computed () = if Random.int 6 = 0 then [ ("$expr", d [ ("$lt", l [ d [ ("$mod", l [ s "$open"; i 7 ]) ]; i 4 ]) ]) ] else [] in
  let some () = d (computed () @ List.map (fun field -> (field, condition field)) (List.sort_uniq compare (List.init (Random.int 4) (fun _ -> pick [ "town"; "town"; "stars"; "word"; "at.day"; "tags"; "open"; "_id"; "_id" ])))) in
  if Random.int 6 = 0 then d [ ("$or", l [ some (); some () ]) ] else some ()

let order () =
  let rec distinct = function [] -> [] | x :: rest -> x :: distinct (List.filter (( <> ) x) rest) in
  d (List.map (fun field -> (field, pick [ up; down ])) (distinct (List.init (1 + Random.int 3) (fun _ -> pick [ "stars"; "stars"; "word"; "town"; "at.hour"; "at.day"; "_id"; "tags"; "open" ]))))

let%test_unit "the first few of many, through every index [budget 10s: it asks each of them]" =
  Random.init 31;
  let by_entries = ref 0 and by_their_beginning = ref 0 and asked = ref 0 and spared = ref 0 and by_their_id = ref 0 in
  let try_with kind =
    with_db (fun db ->
        let c = Engine.collection db "t" in
        let docs = List.init n (document kind) in
        ignore (Engine.insert_many db c docs);
        List.iter (index db c) indexes;
        let by_id = List.sort (fun a b -> let id x = Query.Key_codec.encode (Option.get (Bson.get x "_id")) in String.compare (id a) (id b)) in
        let known_ids = List.map (fun x -> Option.get (Bson.get x "_id")) docs in
        let one ?tx docs =
          let q = query known_ids and sort = order () and skip = pick [ 0; 0; 0; 3; 70 ] and limit = pick [ None; Some 1; Some 5; Some 25; Some 25; Some 200 ] in
          let matches = Query.Matcher.matches (Query.Matcher.compile q) and by = Query.Sorter.compile sort in
          let expected = drop skip (Query.Sorter.sort_by by Fun.id (List.to_seq (List.filter matches docs))) in
          let expected = match limit with Some n -> take n expected | None -> expected in
          let keys docs = List.map (fun x -> List.map fst (Query.Sorter.keys by x)) docs in
          (* Those that are equal come by their ids, unless an index gives them in order: then they come as they lie there. *)
          let is_right hint how ~by_index found =
            let are_right =
              if by_index then
                List.equal (List.equal Bson.equal) (keys expected) (keys found) && List.for_all matches found && List.length (List.sort_uniq compare (ids found)) = List.length found
              else ids expected = ids found
            in
            if not are_right then
              fail
                (Printf.sprintf "%s sort %s skip %d limit %d by %s, %s: %d given, %d expected\n%s" (Bson.to_string q) (Bson.to_string sort) skip (Option.value limit ~default:0)
                   (Option.value hint ~default:"what is chosen") how (List.length found) (List.length expected) (Bson.to_string (Engine.explain db ~sort ?limit c q)))
          in
          let through hint =
            let effort = Effort.make () in
            let found = Engine.find db ~effort ?tx ?hint ~sort ~skip ?limit c q in
            let by_index = List.exists (fun (look : Effort.look) -> look.plan.sorted) (Effort.looks effort) in
            is_right hint "at once" ~by_index found;
            let look (look : Effort.look) =
              let is_of_index = List.exists (fun (scan : _ Query.Plan.scan) -> scan.source <> Records) look.plan.scans in
              if is_of_index && look.plan.exact && List.mem_assoc "_id" (Bson.fields q) then incr by_their_id;
              if (not look.plan.sorted) && look.plan.scans <> [] then begin
                incr asked;
                let has test = List.exists (fun (scan : _ Query.Plan.scan) -> test scan.sort_key) look.plan.scans in
                if Query.Plan.sorts_entries look.plan then incr by_entries else if has (fun key -> key.places <> []) then incr by_their_beginning;
                if look.documents < look.matched then incr spared
              end
            in
            List.iter look (Effort.looks effort);
            if Random.int 5 = 0 then is_right hint "in parts" ~by_index (to_its_end ?tx (Engine.cursor db ?hint c ~sort ~skip ~limit:(Option.value limit ~default:0) q) (1 + Random.int 90))
          in
          List.iter through (None :: Some "_id_" :: List.map (fun keys -> Some (name_of keys)) indexes)
        in
        let docs = by_id docs in
        for _ = 1 to 120 do one docs done;
        (* what a transaction has written lies in pages of its own *)
        let tx = Engine.begin_txn db in
        Fun.protect ~finally:(fun () -> Engine.abort_txn db tx) @@ fun () ->
        let change x =
          let id = Option.get (Bson.get x "_id") in
          match Random.int 6 with
          | 0 -> ignore (Engine.remove db ~tx c (d [ ("_id", id) ])); None
          | 1 | 2 ->
            let other = d (("_id", id) :: List.tl (Bson.fields (document `Numbers (Random.int n)))) in
            ignore (Engine.update db ~tx c ~multi:false ~upsert:false (d [ ("_id", id) ]) other);
            Some other
          | _ -> Some x
        in
        let now = List.filter_map change docs in
        for _ = 1 to 40 do one ~tx now done)
  in
  List.iter try_with [ `Numbers; `Texts; `Short; `Mixed ];
  check (Printf.sprintf "%d sorted, %d by entries, %d by their beginning, %d with fewer documents, %d where they know all of the _id" !asked !by_entries !by_their_beginning !spared !by_their_id)
    (!by_entries > 300 && !by_their_beginning > 300 && !spared > 300 && !by_their_id > 150)

(* Where all the others can only come later, nobody looks at them: behind the first ones and those with the same value, and in each group of an index. *)
let%test_unit "what can only come later is not even read" =
  Random.init 7;
  with_db (fun db ->
      let c = Engine.collection db "shops" and n = 9000 in
      let shop k =
        let some = if k mod 3 = 0 then [] else [ ("score", i (k mod 1000)) ] in
        d
          ([ ("_id", i k); ("kind", i (k mod 10)); ("rating", i (Random.int 100_000)); ("stars", i (k mod 5)); ("at", i (k * 7)); ("name", s (string_of_int (Random.int 5000)));
             ("tags", if k mod 4 = 0 then l [] else l [ i (k mod 9); i (k mod 11) ]) ]
           @ some)
      in
      let docs = List.init n shop in
      ignore (Engine.insert_many db c docs);
      List.iter (index db c) [ [ ("at", up) ]; [ ("kind", up); ("rating", up) ]; [ ("stars", up) ]; [ ("score", up) ]; [ ("tags", up); ("at", up) ] ];
      let is ?(q = d []) ?hint sort through ~entries ~documents =
        let sort = d sort and effort = Effort.make () in
        let matches = Query.Matcher.matches (Query.Matcher.compile q) in
        let expected = Query.Sorter.sort_by ~limit:10 (Query.Sorter.compile sort) Fun.id (List.to_seq (List.filter matches docs)) in
        let what = Bson.to_string q ^ " sort " ^ Bson.to_string sort in
        check_ids what (ids expected) (Engine.find db ~effort ?hint ~sort ~limit:10 c q);
        let name (scan : Query.Plan.about Query.Plan.scan) = match scan.source with Entries { spec; _ } -> spec.name | Records -> "_id_" in
        let ways = List.concat_map (fun (look : Effort.look) -> List.map name look.plan.scans) (Effort.looks effort) in
        check
          (Printf.sprintf "%s: %s, %d entries, %d documents" what (String.concat " " ways) (Effort.keys effort) (Effort.documents effort))
          (ways = [ through ] && Effort.keys effort <= entries && Effort.documents effort <= documents)
      in
      is [ ("at", down); ("name", up) ] "at_1" ~entries:60 ~documents:30;
      is [ ("at", up); ("_id", down) ] "at_1" ~entries:60 ~documents:10;
      is [ ("at", down); ("name", up) ] ~q:(d [ ("stars", d [ ("$ne", i 1) ]) ]) "at_1" ~entries:90 ~documents:60;
      is [ ("rating", down); ("_id", up) ] "kind_1_rating_1" ~entries:200 ~documents:10;
      is [ ("rating", up); ("name", up) ] "kind_1_rating_1" ~entries:200 ~documents:60;
      is [ ("rating", up) ] ~q:(d [ ("kind", d [ ("$gt", i 2); ("$lt", i 7) ]) ]) "kind_1_rating_1" ~entries:120 ~documents:10;
      (* a fifth of them have the best one, and a third have none, which comes first *)
      is [ ("stars", down); ("name", up) ] "stars_1" ~entries:((n / 5) + 60) ~documents:((n / 5) + 30);
      is [ ("score", up); ("_id", down) ] "score_1" ~entries:((n / 3) + 60) ~documents:10;
      is [ ("score", down); ("name", up) ] "score_1" ~entries:60 ~documents:30;
      is [ ("at", down) ] ~q:(d [ ("tags", d [ ("$lt", i 4) ]) ]) ~hint:"tags_1_at_1" "tags_1_at_1" ~entries:120 ~documents:10)

(* An index with the order in its entries spares much if those that match lie everywhere in it. If all of them come last, it is left for one that leads to fewer
   documents. *)
let%test_unit "a sort that takes too long is given up" =
  with_db (fun db ->
      let c = Engine.collection db "shops" and n = 9000 in
      let shop k =
        let is_open = k mod 4 = 0 in
        d [ ("_id", i k); ("town", s "Hof"); ("kind", i (k mod 5)); ("stars", i (if is_open then k mod 7 else 7 + (k mod 11))); ("open", Bson.bool is_open); ("new", Bson.bool (k mod 4 = 1)) ]
      in
      let docs = List.init n shop in
      ignore (Engine.insert_many db c docs);
      List.iter (index db c) [ [ ("town", up); ("kind", up); ("stars", up) ]; [ ("open", up) ]; [ ("new", up) ] ];
      let ask field =
        let q = d [ ("town", s "Hof"); (field, Bson.bool true) ] and sort = d [ ("stars", down); ("_id", up) ] and effort = Effort.make () in
        let matches = Query.Matcher.matches (Query.Matcher.compile q) in
        let expected = Query.Sorter.sort_by ~limit:5 (Query.Sorter.compile sort) Fun.id (List.to_seq (List.filter matches docs)) in
        check_ids field (ids expected) (Engine.find db ~effort ~sort ~limit:5 c q);
        let name (scan : Query.Plan.about Query.Plan.scan) = match scan.source with Entries { spec; _ } -> spec.name | Records -> "_id_" in
        (List.concat_map (fun (look : Effort.look) -> List.map name look.plan.scans) (Effort.looks effort), Effort.documents effort)
      in
      let is field through most =
        let ways, looked_at = ask field in
        check (Printf.sprintf "%s: %s, %d looked at" field (String.concat " " ways) looked_at) (ways = [ through ] && looked_at < most)
      in
      is "new" "town_1_kind_1_stars_1" 300;
      is "open" "open_1" (2 * n / 4))
