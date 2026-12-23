(* The same program on every kind of database: in memory, on disk, and on a MongoDB server on this computer. *)

let documents = 20_000
let d = Bson.doc
let i = Bson.int
let id n = d [ ("_id", Bson.str (Printf.sprintf "u%07d" n)) ]

let document n =
  d
    [ ("_id", Bson.str (Printf.sprintf "u%07d" n)); ("uid", i (n mod 2000)); ("status", i (n mod 5)); ("score", i (n * 7919 mod 1000)); ("created", i n);
      ("payload", Bson.str "the quick brown fox jumps over the lazy dog 0123456789") ]

let up = i 1
let down = i (-1)

let indexes =
  [ ("uid", d [ ("uid", up) ]); ("score", d [ ("score", up) ]); ("created", d [ ("created", up) ]); ("feed", d [ ("status", up); ("created", down) ]) ]

let cases : (string * int * (Burrow_db.collection -> int -> unit)) list =
  let find ?sort ?limit c selector = ignore (Burrow_db.find c (Backend.query ~selector ?sort ?limit ())) in
  let inc = d [ ("$inc", d [ ("score", i 1) ]) ] in
  [ ("find by _id", 300, fun c n -> find c (id (n * 7 mod documents)));
    ("find 10 by an index", 200, fun c n -> find c (d [ ("uid", i (n mod 2000)) ]));
    ("find 1000 by a range", 20, fun c n -> let low = n * 7 mod 950 in find c (d [ ("score", d [ ("$gte", i low); ("$lt", i (low + 50)) ]) ]));
    ("a page of a feed", 200, fun c n -> find c (d [ ("status", i (n mod 5)) ]) ~sort:(d [ ("created", down) ]) ~limit:20);
    ("count 4000", 50, fun c n -> ignore (Burrow_db.count c (d [ ("status", i (n mod 5)) ])));
    ("find without an index", 2, fun c n -> find c (d [ ("payload", i n) ]));
    ("group all", 2, fun c _ -> ignore (Burrow_db.aggregate c [ d [ ("$group", d [ ("_id", Bson.str "$status"); ("n", d [ ("$sum", Bson.str "$score") ]) ]) ] ]));
    ("insert, 4 indexes", 40, fun c n -> ignore (Burrow_db.insert c (document (documents + n))));
    ("update by _id", 40, fun c n -> ignore (Burrow_db.update c ~multi:false ~upsert:false (id (n * 7 mod documents)) inc));
    ("a transaction of two", 20,
     fun c n -> Burrow_db.transaction (fun () -> List.iter (fun n -> ignore (Burrow_db.update c ~multi:false ~upsert:false (id n) inc)) [ n; n + 1 ])) ]

(* the best of some rounds, for a computer has other things to do as well *)
let rounds = 10

let time times f =
  let round k =
    let start = Unix.gettimeofday () in
    for n = k * times to ((k + 1) * times) - 1 do f n done;
    (Unix.gettimeofday () -. start) /. float times *. 1e6
  in
  List.fold_left Float.min infinity (List.init rounds round)

let measure db =
  let c = Burrow_db.collection db "bench" in
  List.iter (fun (name, keys) -> Burrow_db.ensure_index c ~name ~keys ~unique:false ~sparse:false) indexes;
  Burrow_db.transaction (fun () -> for n = 0 to documents - 1 do ignore (Burrow_db.insert c (document n)) done);
  let run (_, times, f) = f c 0; time times (fun n -> f c (n + 1)) in
  List.map run cases

let () =
  Burrow_mongoc.install ();
  let dir = Filename.temp_dir "burrow-bench" "" in
  let on address = Eio_main.run (fun _ -> Eio.Switch.run (fun sw -> measure (Burrow_db.connect ~sw address))) in
  let disk level = ("sync=" ^ level, on (Printf.sprintf "burrow://%s/%s/main?sync=%s" dir level level)) in
  let ours = ("memory", on ":memory:") :: List.map disk [ "full"; "relaxed"; "none" ] in
  let theirs = if Burrow_mongoc.Mongod.find () = None then [] else [ ("mongod", Burrow_mongoc.Mongod.with_ (fun s -> on (Burrow_mongoc.Mongod.uri ~db:"b" s))) ] in
  let columns = ours @ theirs in
  Printf.printf "%d documents, µs for one operation\n\n%-24s" documents "";
  List.iter (fun (name, _) -> Printf.printf "%14s" name) columns;
  List.iteri
    (fun row name -> Printf.printf "\n%-24s" name; List.iter (fun (_, times) -> Printf.printf "%14.1f" (List.nth times row)) columns)
    (List.map (fun (name, _, _) -> name) cases);
  print_newline ();
  ignore (Sys.command ("rm -r " ^ Filename.quote dir))
