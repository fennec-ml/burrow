(* What GridFS does on every database is in the contract. This is what only its own collections show. *)

open Hunt_unit

module Files = Gridfs.Make (Memory)

let () = Query.Calendar.now := fun () -> 1_700_000_000_000L

let bytes n = String.init n (fun i -> Char.chr (((i * 131) + 7) land 255))

let bucket () =
  let all = Hashtbl.create 2 in
  let open_ name = match Hashtbl.find_opt all name with Some c -> c | None -> let c = Minimongo.create () in Hashtbl.replace all name c; c in
  (Files.bucket ~chunk_size:64 open_, open_)

let () =
  test_unit "the documents are those that MongoDB's own tools write" (fun () ->
      let files, open_ = bucket () in
      let id = Files.put files ~filename:"z" ~metadata:(Bson.doc [ ("owner", Bson.str "ada") ]) (bytes 130) in
      check_eq "file" ~show:Bson.to_string
        ~expected:
          (Bson.doc
             [ ("_id", Object_id id); ("length", Int64 130L); ("chunkSize", Int 64); ("uploadDate", Date 1_700_000_000_000L);
               ("filename", String "z"); ("metadata", Bson.doc [ ("owner", Bson.str "ada") ]) ])
        ~got:(Option.get (Files.stat files id));
      let chunks = Memory.find (open_ "fs.chunks") (Backend.query ~sort:(Bson.doc [ ("n", Int 1) ]) ()) in
      check_eq "chunks" ~expected:[ Some 0; Some 1; Some 2 ] ~got:(List.map (fun c -> Bson.get_int c "n") chunks);
      check "of the file" (List.for_all (fun c -> Bson.get c "files_id" = Some (Object_id id)) chunks);
      check_eq "indexes" ~expected:[ "files_id_1_n_1" ] ~got:(List.filter (( <> ) "_id_") (Memory.index_names (open_ "fs.chunks"))));
  test_unit "a file with a hole is an error, not a shorter file" (fun () ->
      let files, open_ = bucket () in
      let id = Files.put files (bytes 200) in
      ignore (Memory.remove (open_ "fs.chunks") (Bson.doc [ ("n", Int 1) ]));
      check_raises "hole" (function Failure _ -> true | _ -> false) (fun () -> Files.get files id));
  test_unit "numbers that no file has" (fun () ->
      let files, open_ = bucket () in
      let id = Files.put files (bytes 200) in
      let part from length = let all = Buffer.create 200 in ignore (Files.read files id ~from ~length (Buffer.add_string all)); Buffer.contents all in
      check_eq "all from there on" ~show:Fun.id ~expected:(String.sub (bytes 200) 150 50) ~got:(part 150 max_int);
      let with_ name v = ignore (Minimongo.update (open_ "fs.files") (Bson.doc []) (Bson.doc [ ("$set", Bson.doc [ (name, v) ]) ])) in
      let is_no_file what = check_raises what (function Failure _ -> true | _ -> false) (fun () -> Files.get files id) in
      with_ "length" (Float 1e300);
      is_no_file "longer than its pieces";
      List.iter (fun size -> with_ "chunkSize" size; is_no_file (Bson.to_string size)) [ Int 0; Int (-64); Float nan; Float neg_infinity ]);
  test_unit "one whose source fails leaves nothing" (fun () ->
      let files, open_ = bucket () in
      let parts = ref 0 in
      let next () = incr parts; if !parts > 3 then failwith "gone" else Some (bytes 100) in
      check_raises "raises on" (function Failure _ -> true | _ -> false) (fun () -> Files.write files next);
      check_eq "chunks" ~expected:0 ~got:(Memory.count (open_ "fs.chunks") (Bson.doc [])))

let () = exit (run ())
