(* Documents with as many levels as they may have, paths of as many names, and what the catalog keeps that is as deep. *)
open Support

let path n = String.concat "." (List.init n (fun _ -> "a"))
let rec levels n v = if n = 0 then v else levels (n - 1) (d [ ("a", v) ])
let me n = d [ ("_id", i n) ]
let show_number = string_of_int

let%test_unit "a document as deep as it may be, however it comes to be so" =
  with_docs (List.init 6 (fun n -> me n)) (fun db c ->
      let update ?(upsert = false) n change = ignore (Engine.update db c ~multi:false ~upsert (me n) change) in
      update 0 (set [ (path 180, i 1) ]);
      update 1 (l [ set [ (path 180, i 1) ] ]);
      update 2 (levels 179 (d [ ("a", i 1) ]));
      update ~upsert:true 7 (set [ (path 180, i 1) ]);
      ignore (Engine.insert db c (d [ ("_id", i 8); ("a", levels 179 (i 1)) ]));
      let too_deep = [ set [ (path 181, i 1) ]; l [ set [ (path 181, i 1) ] ]; levels 180 (d [ ("a", i 1) ]); d [ ("$push", d [ ("l", levels 179 (i 1)) ]) ] ] in
      List.iter (fun change -> refused 15 (fun () -> update 3 change); refused 15 (fun () -> update ~upsert:true 9 change)) too_deep;
      refused 15 (fun () -> Engine.insert db c (levels 180 (d [ ("a", i 1) ])));
      let ids_of docs = List.sort compare (ids docs) in
      let deep = [ "0"; "1"; "2"; "7"; "8" ] in
      check "nothing of it is there" (ids_of (Engine.find db c all) = [ "0"; "1"; "2"; "3"; "4"; "5"; "7"; "8" ]);
      let all_do what =
        check (what ^ ": found") (ids_of (Engine.find db c (d [ (path 180, i 1) ])) = deep && ids_of (Engine.find db c (levels 180 (i 1))) = deep);
        List.iter (fun field -> check (what ^ ": sorted") (ids_of (Engine.find db c ~sort:(d [ (field, down) ]) ~limit:5 all) = deep)) [ "a"; path 90; path 180 ];
        check_eq (what ^ ": values") ~show:show_number ~expected:1 ~got:(List.length (Engine.distinct db c "a" all));
        let groups = Engine.aggregate db c [ d [ ("$group", d [ ("_id", s "$a"); ("most", d [ ("$max", s "$a") ]) ]) ] ] in
        check_eq (what ^ ": groups") ~show:show_number ~expected:2 ~got:(List.length groups)
      in
      all_do "without an index";
      List.iter (fun field -> index db c [ (field, up) ]) [ "a"; path 90; path 180 ];
      all_do "with one")

(* More than 1 and less than 3: two elements of an array do that together, so that no range of an index has both. Whether there is an
   array is known of each name of a path, of however many. *)
let%test_unit "an array behind any name of a long path" =
  let dir = directory () in
  let places = List.concat_map (fun n -> List.map (fun at -> (n, at)) (List.sort_uniq compare [ 1; (n + 1) / 2; n - 1; n ])) [ 2; 29; 30; 31; 32; 33; 62; 63; 64; 65; 128; 179 ] in
  let found db (n, at) =
    let c = Engine.collection db (Printf.sprintf "c_%d_%d" n at) and between = d [ (path n, d [ ("$gt", i 1); ("$lt", i 3) ]) ] in
    check_eq (Printf.sprintf "%d names, an array behind the %dth" n at) ~show:show_number ~expected:1 ~got:(Engine.count db c ~hint:"it" between)
  in
  with_db ~dir (fun db ->
      let one (n, at) =
        let c = Engine.collection db (Printf.sprintf "c_%d_%d" n at) in
        let end_ = List.map (fun v -> levels (n - at) (i v)) [ 0; 5 ] in
        ignore (Engine.insert db c (levels at (l end_)));
        Engine.ensure_index db c ~name:"it" ~keys:(d [ (path n, up) ]) ~unique:false ~sparse:false
      in
      List.iter one places;
      List.iter (found db) places);
  with_db ~dir (fun db -> List.iter (found db) places)

(* What is written there and cannot be read is a database that does not open any more. *)
let%test_unit "what the catalog keeps can be read again" =
  let dir = directory () in
  let deep n = levels n (i 1) in
  let kept = ref [] in
  with_db ~dir (fun db ->
      for n = 150 to 205 do
        let attempt kind f =
          let c = Engine.collection db (Printf.sprintf "%s%d" kind n) in
          match f c with () -> kept := (kind, n) :: !kept | exception Refused.Refused (15, _) -> ()
        in
        attempt "validator" (fun c -> Engine.create_collection db c ?validation:(Validation.make (d [ ("a", deep n) ])) ());
        attempt "partial" (fun c -> index ~partial:(d [ ("a", deep n) ]) db c [ ("b", up) ]);
        attempt "view" (fun c -> Engine.create_collection db c ~kind:(Kind.view ~on:"t" [ d [ ("$match", d [ ("a", deep n) ]) ] ]) ())
      done);
  let deepest kind = List.fold_left (fun most (k, n) -> if k = kind then max most n else most) 0 !kept in
  List.iter (fun kind -> check (Printf.sprintf "%s: %d levels" kind (deepest kind)) (deepest kind >= 180 && deepest kind < 200)) [ "validator"; "partial"; "view" ];
  with_db ~dir (fun db ->
      List.iter (fun (kind, n) -> check "it is there" (Option.is_some (Engine.collection_opt db (Printf.sprintf "%s%d" kind n)))) !kept;
      check "and in force" (Validation.rule (Option.get (Engine.validation (Engine.collection db "validator180"))) = Some (d [ ("a", deep 180) ])))

let () = exit (run ())
