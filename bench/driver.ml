(* The way to a MongoDB server: one of each, alone and with many fibers at once. [DRIVER_URI] names a server that is there, otherwise
   one is started. *)

module Client = Burrow_mongoc.Client

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let documents = 20_000
let id n = s (Printf.sprintf "u%07d" (n * 7 mod documents))

let document id n =
  d
    [ ("_id", id); ("uid", i (n mod 2000)); ("status", i (n mod 5)); ("score", i (n * 7919 mod 1000)); ("created", i n);
      ("payload", s "the quick brown fox jumps over the lazy dog 0123456789") ]

let fresh = ref 0
let new_id () = incr fresh; s (Printf.sprintf "o%d-%09d" (Unix.getpid ()) !fresh)
let bump = d [ ("$inc", d [ ("score", i 1) ]) ]

let commands client ~db =
  let run = Client.ask (Client.any client) ~db in
  let many n = ignore (run Read [ ("find", s "bench"); ("filter", d []); ("limit", i n); ("batchSize", i 1_000_000) ]) in
  [ ("find by _id", [ 3000; 10_000; 20_000 ], fun n -> ignore (run Read [ ("find", s "bench"); ("filter", d [ ("_id", id n) ]) ]));
    ("find 100", [ 2000; 5000; 10_000 ], fun _ -> many 100);
    ("find 10000", [ 40; 100; 200 ], fun _ -> many 10_000);
    ("insert", [ 1500; 5000; 10_000 ], fun n -> ignore (run Once [ ("insert", s "inserts"); ("documents", Array [ document (new_id ()) n ]) ]));
    ("update", [ 1500; 5000; 10_000 ],
     fun n ->
       let one = d [ ("q", d [ ("_id", id n) ]); ("u", bump); ("multi", Bool false); ("upsert", Bool false) ] in
       ignore (run Once [ ("update", s "bench"); ("updates", Array [ one ]) ])) ]

let collections db =
  let c = Burrow_db.collection db "bench" and inserts = Burrow_db.collection db "inserts" in
  let find ?limit selector = ignore (Burrow_db.find c (Backend.query ~selector ?limit ())) in
  [ ("find by _id", [ 3000; 10_000; 20_000 ], fun n -> find (d [ ("_id", id n) ]));
    ("find 100", [ 2000; 5000; 10_000 ], fun _ -> find ~limit:100 (d []));
    ("find 10000", [ 40; 100; 200 ], fun _ -> find ~limit:10_000 (d []));
    ("insert", [ 1500; 5000; 10_000 ], fun n -> ignore (Burrow_db.insert inserts (document (new_id ()) n)));
    ("update", [ 1500; 5000; 10_000 ], fun n -> ignore (Burrow_db.update c ~multi:false ~upsert:false (d [ ("_id", id n) ]) bump));
    ("insert 1000", [ 20; 50; 50 ], fun n -> ignore (Burrow_db.insert_many inserts (List.init 1000 (fun _ -> document (new_id ()) n))));
    ("update 1000", [ 20; 50; 50 ],
     fun n ->
       let one k : Backend.write = Update { selector = d [ ("_id", id (n + k)) ]; change = bump; multi = false; upsert = false; filters = [] } in
       ignore (Burrow_db.write c ~ordered:false (List.init 1000 one))) ]

let run f ~fibers ~times =
  let left = ref times in
  let rec work () = if !left > 0 then (decr left; f !left; work ()) in
  let start = Unix.gettimeofday () in
  Eio.Fiber.all (List.init fibers (fun _ -> work));
  (Unix.gettimeofday () -. start) /. float times *. 1e6

let fibers = [ 1; 16; 200 ]

let show name cases =
  Printf.printf "%-14s%s\n%!" name (String.concat "" (List.map (Printf.sprintf "%12d") fibers));
  List.iter
    (fun (name, times, f) ->
      Printf.printf "%-14s" name;
      List.iter2
        (fun fibers times ->
          ignore (run f ~fibers ~times:((times / 10) + 1));
          Printf.printf "%12.1f%!" (List.fold_left Float.min infinity (List.init 3 (fun _ -> run f ~fibers ~times))))
        fibers times;
      print_newline ())
    cases

let measure uri =
  let name = match Url.parse uri with Ok (Mongo { db; _ }) -> db | _ -> failwith "DRIVER_URI is not the address of a MongoDB server" in
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Burrow_db.connect ~sw uri in
  let c = Burrow_db.collection db "bench" in
  if Burrow_db.count c (d []) <> documents then begin
    ignore (Burrow_db.remove c (d []));
    ignore (Burrow_db.insert_many c (List.init documents (fun n -> document (s (Printf.sprintf "u%07d" n)) n)))
  end;
  show "Client" (commands (Client.connect ~sw uri) ~db:name);
  show "Burrow_db" (collections db)

let () =
  Burrow_mongoc.install ();
  match Sys.getenv_opt "DRIVER_URI" with
  | Some uri -> measure uri
  | None -> Burrow_mongoc.Mongod.with_ (fun server -> measure (Burrow_mongoc.Mongod.uri ~db:"b" server))
