(* What the engine takes for one of each, alone and with others at the same time. See ../doc for how that compares. *)

module Engine = Burrow.Engine

let insert db c x = ignore (Engine.insert db c x)
let find db c ?sort ?limit ?fields q = Engine.find db c ?sort ?limit ?fields q
let count db c q = Engine.count db c q
let update db c q u = ignore (Engine.update db c ~multi:false ~upsert:false q u)
let aggregate db c l = Engine.aggregate db c l

let observe db c selector =
  ignore (Engine.observe db c (Backend.query ~selector ()) ignore : unit -> unit)
(* ---- *)

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let n = 20_000

let doc k =
  d
    [ ("_id", s (Printf.sprintf "u%07d" k)); ("uid", i (k mod 2000)); ("status", i (k mod 5)); ("score", i (k mod 1000)); ("created", i k);
      ("payload", s "the quick brown fox jumps over the lazy dog 0123456789") ]

(* the median of several runs, in microseconds for one *)
let time name ?(runs = 7) times f =
  let run () =
    let t = Unix.gettimeofday () in
    for k = 0 to times - 1 do f k done;
    (Unix.gettimeofday () -. t) /. float_of_int times *. 1e6
  in
  let l = List.sort compare (List.init runs (fun _ -> run ())) in
  Printf.printf "  %-42s %10.2f us\n%!" name (List.nth l (runs / 2))

let directory () =
  let dir = Filename.temp_dir "burrow-bench" "" in
  at_exit (fun () -> ignore (Sys.command (Filename.quote_command "rm" [ "-rf"; dir ])));
  dir

let with_indexes db =
  let c = Engine.collection db "t" in
  let index name keys = Engine.ensure_index db c ~name ~keys:(d keys) ~unique:false ~sparse:false in
  index "uid" [ ("uid", i 1) ];
  index "score" [ ("score", i 1) ];
  index "created" [ ("created", i (-1)) ];
  index "feed" [ ("status", i 1); ("created", i (-1)) ];
  c

let id k = d [ ("_id", s (Printf.sprintf "u%07d" (k * 7919 mod n))) ]
let bump = d [ ("$inc", d [ ("score", i 1) ]) ]

(* What a write waits for makes the difference, and how many wait at a time. *)
let writes ~sw (name, durability) =
  Printf.printf "writes with sync=%s, 4 indexes\n" name;
  let db = Engine.open_ ~sw ~durability (directory ()) in
  let c = with_indexes db in
  ignore (Engine.insert_many db c (List.init n doc));
  let next = ref n in
  let writer times () = for _ = 1 to times do incr next; insert db c (doc !next) done in
  let runs, times = if durability = Burrow.Store.Full then (3, 40) else (7, 2000) in
  time "insert" ~runs times (fun _ -> writer 1 ());
  List.iter
    (fun writers ->
      let each = 8000 / writers in
      let of_all = float_of_int (each * writers) in
      let t = Unix.gettimeofday () in
      Eio.Fiber.all (List.init writers (fun _ -> writer each));
      Printf.printf "  %-42s %10.2f us\n%!" (Printf.sprintf "insert, %d writers" writers) ((Unix.gettimeofday () -. t) /. of_all *. 1e6))
    (if durability = Full then [ 20; 200; 1000 ] else []);
  time "update by _id" ~runs times (fun k -> update db c (id k) bump);
  time "insert 1000 together, all of them" 5 (fun _ -> let from = !next in next := from + 1000; ignore (Engine.insert_many db c (List.init 1000 (fun k -> doc (from + k)))));
  Engine.close db

let () =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:Burrow.Store.No_sync (directory ()) in
  let c = with_indexes db in
  Printf.printf "%d documents, 4 indexes\n" n;
  time "insert" ~runs:1 n (fun k -> insert db c (doc k));
  let sort = d [ ("created", i (-1)) ] in
  let is name times ?sort ?limit ?fields q = time name times (fun k -> ignore (Sys.opaque_identity (find db c ?sort ?limit ?fields (q k)))) in
  is "find by _id" 5000 id;
  is "find 10 by index" 2000 (fun k -> d [ ("uid", i (k mod 2000)) ]);
  is "find 4000 by index" 20 (fun k -> d [ ("status", i (k mod 5)) ]);
  is "find 1000 in a range" 50 (fun k -> d [ ("score", d [ ("$gte", i (k * 10)); ("$lt", i ((k * 10) + 50)) ]) ]);
  is "find 20 of a feed" 2000 ~sort ~limit:20 (fun k -> d [ ("status", i (k mod 5)) ]);
  is "find 20 of three feeds" 500 ~sort ~limit:20 (fun _ -> d [ ("status", d [ ("$in", Bson.array [ i 1; i 2; i 4 ]) ]) ]);
  is "find 1000, two fields of each" 50 ~fields:(d [ ("uid", i 1) ]) (fun k -> d [ ("score", d [ ("$gte", i (k * 10)); ("$lt", i ((k * 10) + 50)) ]) ]);
  is "find one among all" 5 (fun k -> d [ ("payload", s "x"); ("k", i k) ]);
  is "sort all, take 20" 5 ~sort:(d [ ("payload", i 1); ("score", i 1) ]) ~limit:20 (fun _ -> d []);
  time "count 4000 by index" 500 (fun k -> ignore (count db c (d [ ("status", i (k mod 5)) ])));
  time "group all" ~runs:3 3 (fun _ ->
      ignore (aggregate db c [ d [ ("$group", d [ ("_id", s "$status"); ("n", d [ ("$sum", s "$score") ]) ]) ] ]));
  time "update by _id" 2000 (fun k -> update db c (id k) bump);
  for k = 1 to 10_000 do observe db c (d [ ("uid", i k) ]) done;
  time "update by _id, 10 000 live queries" 2000 (fun k -> update db c (id k) bump);
  Engine.close db;
  List.iter (writes ~sw) [ ("full", Burrow.Store.Full); ("relaxed", Relaxed); ("none", No_sync) ]
