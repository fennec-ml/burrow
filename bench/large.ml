(* A shop with many orders, on Burrow and on a mongod: what it takes to load it, to build its indexes, and to read and write a little
   or all of it. The heap is the most that OCaml had meanwhile, which should not grow with the shop.

   large.exe 1000000                      with a mongod of its own, if one is installed
   large.exe 1000000 mongodb://localhost  with one that is there, whose database "large" is dropped *)

module Engine = Burrow.Engine
module Client = Burrow_mongoc.Client

let orders = if Array.length Sys.argv > 1 then int_of_string Sys.argv.(1) else 200_000
let users = max 1 (orders / 4)
let d = Bson.doc
let i = Bson.int
let s = Bson.str
let l = Bson.array
let f = Bson.float

(* ---- the shop: each document is made from its number alone ------------------------------------------------- *)

(* the [k]th number of the document [n], below [below], as if by chance *)
let some n k below =
  let mixed n shift factor = (n lxor (n lsr shift)) * factor in
  mixed (mixed ((n * 64) + k + 0x1e3779b97f4a7c15) 30 0x3f58476d1ce4e5b9) 27 0x14d049bb133111eb land max_int / 64 mod below

(* as one program makes them, 50 in a second *)
let id kind n = Bson.Object_id (Printf.sprintf "%08x%010x%06x" (0x65000000 + (n / 50)) kind (n land 0xffffff))
let user_id = id 1
let order_id = id 2
let date n = Bson.Date (Int64.of_int ((1_700_000_000 + (n * 30)) * 1000))
let words = [| "please"; "leave"; "the"; "parcel"; "with"; "a"; "neighbour"; "if"; "nobody"; "is"; "at"; "home"; "ring"; "twice"; "fragile"; "thanks" |]
let text n k count = s (String.concat " " (List.init count (fun j -> words.(some n (k + j) (Array.length words)))))
let status n = match some n 1 10 with 0 -> "open" | 1 -> "cancelled" | 2 | 3 -> "shipped" | _ -> "paid"
let address n = d [ ("street", text n 40 3); ("city", s (Printf.sprintf "City %03d" (some n 2 500))); ("country", s (Printf.sprintf "C%02d" (some n 3 20))) ]

let user n =
  d
    [ ("_id", user_id n); ("name", text n 20 2); ("email", s (Printf.sprintf "%s.%d@example.com" words.(some n 4 16) n)); ("age", i (18 + some n 5 70));
      ("created", date n); ("address", address n); ("roles", l [ s "buyer"; s "seller" ]); ("about", text n 50 20) ]

let order n =
  let item k =
    d
      [ ("sku", s (Printf.sprintf "SKU-%05d" (some n (10 + k) 10_000))); ("name", text n (60 + k) 3); ("qty", i (1 + k));
        ("price", f (float (some n (30 + k) 20_000) /. 100.)) ]
  in
  d
    [ ("_id", order_id n); ("number", i n); ("user", user_id (some n 6 users)); ("status", s (status n)); ("created", date n);
      ("total", f (float (some n 7 1_000_000) /. 100.)); ("items", l (List.init (1 + some n 8 5) item)); ("ship", address n);
      ("note", text n 80 (some n 9 16)) ]

let indexes =
  let up = i 1 and down = i (-1) in
  [ ("orders", "number", [ ("number", up) ], true); ("orders", "user", [ ("user", up); ("created", down) ], false);
    ("orders", "created", [ ("created", up) ], false); ("orders", "status", [ ("status", up); ("created", down) ], false);
    ("orders", "sku", [ ("items.sku", up) ], false); ("orders", "total", [ ("total", up) ], false);
    ("users", "email", [ ("email", up) ], true); ("users", "city", [ ("address.city", up); ("age", up) ], false) ]

(* ---- what is asked ------------------------------------------------------------------------------------------- *)

let between a b = d [ ("$gte", a); ("$lt", b) ]
let sum v = d [ ("$sum", v) ]
let newest = d [ ("created", i (-1)) ]
let any n below = some n 0 below

(* the name, how often, one of them *)
let queries : (string * int * (Burrow_db.t -> int -> unit)) list =
  let find ?sort ?skip ?limit ?fields c q db =
    ignore (Burrow_db.find (Burrow_db.collection db c) (Backend.query ~selector:(d q) ?sort ?skip ?limit ?fields ()))
  in
  let count c q db = ignore (Burrow_db.count (Burrow_db.collection db c) (d q)) in
  let aggregate c stages db = ignore (Burrow_db.aggregate (Burrow_db.collection db c) (List.map d stages)) in
  let group key more = [ ("$group", d (("_id", key) :: more)) ] in
  let lookup from local foreign =
    [ ("$lookup", d [ ("from", s from); ("localField", s local); ("foreignField", s foreign); ("as", s "found") ]) ]
  in
  let span n many = let from = any n (max 1 (orders - many)) in ("created", between (date from) (date (from + many))) in
  let tenth = max 1 (orders / 10) in
  [ ("find by _id", 5000, fun db n -> find "orders" [ ("_id", order_id (any n orders)) ] db);
    ("find a user's orders, newest first", 2000, fun db n -> find "orders" [ ("user", user_id (any n users)) ] ~sort:newest db);
    ("find 1000 by $in", 5, fun db n -> find "orders" [ ("number", d [ ("$in", l (List.init 1000 (fun k -> i (any (n + k) orders)))) ]) ] db);
    ("find a tenth, by a range", 1, fun db n -> find "orders" [ span n tenth ] db);
    ("find a tenth, two fields of each", 1, fun db n -> find "orders" [ span n tenth ] ~fields:(d [ ("number", i 1); ("total", i 1) ]) db);
    ("a page", 1000, fun db _ -> find "orders" [ ("status", s "open") ] ~sort:newest ~limit:20 db);
    ("a page of two kinds, by $or", 3,
     fun db _ -> find "orders" [ ("$or", l [ d [ ("status", s "open") ]; d [ ("status", s "shipped") ] ]) ] ~sort:newest ~limit:20 db);
    ("a page behind half of all", 3, fun db _ -> find "orders" [] ~sort:newest ~skip:(orders / 2) ~limit:20 db);
    ("a pattern with a beginning", 50, fun db n -> find "users" [ ("email", Regex { pattern = Printf.sprintf "^nobody.%d" (n mod 100); options = "" }) ] db);
    ("a pattern anywhere", 1, fun db _ -> find "orders" [ ("note", Regex { pattern = "fragile twice.*nobody"; options = "" }) ] db);
    ("count by an index", 20, fun db _ -> count "orders" [ ("status", s "paid") ] db);
    ("count without an index", 1, fun db _ -> count "orders" [ ("ship.city", s "City 007"); ("note", d [ ("$ne", s "") ]) ] db);
    ("distinct, 4 values of an index", 1, fun db _ -> ignore (Burrow_db.distinct (Burrow_db.collection db "orders") "status" (d [])));
    ("sort all, the first 20", 1, fun db _ -> find "orders" [] ~sort:(d [ ("ship.city", i 1); ("note", i 1) ]) ~limit:20 db);
    ("sort all, the last 20", 1, fun db _ -> find "orders" [] ~sort:(d [ ("ship.city", i 1); ("note", i 1) ]) ~skip:(orders - 20) db);
    ("$group into 4", 1, fun db _ -> aggregate "orders" [ group (s "$status") [ ("total", sum (s "$total")) ] ] db);
    ("$group by user, the first 10", 1,
     fun db _ -> aggregate "orders" [ group (s "$user") [ ("total", sum (s "$total")) ]; [ ("$sort", d [ ("total", i (-1)) ]) ]; [ ("$limit", i 10) ] ] db);
    ("$unwind, $group by item", 1,
     fun db _ -> aggregate "orders" [ [ ("$unwind", s "$items") ]; group (s "$items.sku") [ ("n", sum (s "$items.qty")) ] ] db);
    ("$lookup of each order's user, $group", 1,
     fun db _ -> aggregate "orders" [ lookup "users" "user" "_id"; group (s "$found.address.country") [ ("total", sum (s "$total")) ] ] db);
    ("$lookup of each user's orders, $group", 1,
     fun db _ -> aggregate "users" [ lookup "orders" "_id" "user"; group Null [ ("n", sum (d [ ("$size", s "$found") ])) ] ] db);
    ("$facet of a count, a page, a $group", 1,
     fun db _ ->
       let part name stages = (name, l (List.map d stages)) in
       let page = [ [ ("$sort", newest) ]; [ ("$limit", i 20) ] ] and by = [ group (s "$status") [ ("n", sum (i 1)) ] ] in
       aggregate "orders" [ [ ("$facet", d [ part "n" [ [ ("$count", s "n") ] ]; part "page" page; part "by" by ]) ] ] db) ]

let writes : (string * int * (Burrow_db.t -> int -> unit)) list =
  let update ~multi q u db = ignore (Burrow_db.update (Burrow_db.collection db "orders") ~multi ~upsert:false (d q) (d u)) in
  let tenth from = [ ("number", between (i (from * orders / 10)) (i ((from + 1) * orders / 10))) ] in
  [ ("insert", 1000, fun db n -> ignore (Burrow_db.insert (Burrow_db.collection db "orders") (order (orders + n))));
    ("update by _id", 1000, fun db n -> update ~multi:false [ ("_id", order_id (any n orders)) ] [ ("$inc", d [ ("total", i 1) ]) ] db);
    ("update a tenth", 1, fun db _ -> update ~multi:true (tenth 2) [ ("$set", d [ ("note", s "seen") ]) ] db);
    ("update all", 1, fun db _ -> update ~multi:true [] [ ("$set", d [ ("seen", Bson.bool true) ]) ] db);
    ("remove a tenth", 1, fun db _ -> ignore (Burrow_db.remove (Burrow_db.collection db "orders") (d (tenth 4)))) ]

(* ---- measuring --------------------------------------------------------------------------------------------------- *)

type side = { db : Burrow_db.t; insert : string -> Bson.t list -> unit; size : unit -> float }

let clock f = let start = Unix.gettimeofday () in f (); (Unix.gettimeofday () -. start) *. 1000.

(* the least of several runs in milliseconds, and the largest heap in MB that was seen at the end of a collection *)
let measured ~runs f =
  Gc.full_major ();
  let words = ref 0 in
  let look () = words := max !words (Gc.quick_stat ()).heap_words in
  let alarm = Gc.create_alarm look in
  let best = List.fold_left Float.min infinity (List.init runs f) in
  Gc.delete_alarm alarm;
  look ();
  (best, float !words *. 8. /. 1e6)

let load side (name, make, many) =
  let batch n = let docs = List.init 1000 (fun k -> make ((n * 1000) + k)) in clock (fun () -> side.insert name docs) in
  let batches = many / 1000 in
  ("load 1000 " ^ name, measured ~runs:1 (fun _ -> List.fold_left ( +. ) 0. (List.init batches batch) /. float batches))

let index side (c, name, keys, unique) =
  let build () = Burrow_db.ensure_index (Burrow_db.collection side.db c) ~name ~keys:(d keys) ~unique ~sparse:false in
  ("index " ^ c ^ "." ^ name, measured ~runs:1 (fun _ -> clock build))

let ask side ~runs (name, times, f) =
  (* a write happens only once *)
  if runs > 1 then f side.db 0;
  let run r = clock (fun () -> for n = 1 to times do f side.db ((r * times) + n) done) /. float times in
  (name, measured ~runs run)

let measure side =
  let loaded = List.map (load side) [ ("users", user, users); ("orders", order, orders) ] in
  let built = List.map (index side) indexes in
  let size = side.size () in
  let asked = List.map (ask side ~runs:3) queries in
  (loaded @ built @ asked @ List.map (ask side ~runs:1) writes, size)

let burrow () =
  let dir = Filename.temp_dir "burrow-bench" "" in
  Fun.protect ~finally:(fun () -> ignore (Sys.command (Filename.quote_command "rm" [ "-r"; dir ]))) @@ fun () ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let engine = Engine.open_ ~sw ~durability:Burrow.Store.No_sync dir in
  measure
    { db = Burrow_db.embedded engine;
      insert = (fun name docs -> ignore (Engine.insert_many engine (Engine.collection engine name) docs));
      size = (fun () -> Int64.to_float (Engine.usage engine).used_bytes) }

let mongod address =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let run = Client.run (Client.connect ~sw address) ~db:"large" in
  ignore (run [ ("dropDatabase", i 1) ]);
  measure
    { db = Burrow_db.connect ~sw address;
      insert = (fun name docs -> ignore (run [ ("insert", s name); ("documents", l docs) ]));
      size = (fun () -> Option.value ~default:0. (Bson.get_float (run [ ("dbStats", i 1) ]) "totalSize")) }

let () =
  Burrow_mongoc.install ();
  let ours, our_size = burrow () in
  let theirs =
    if Array.length Sys.argv > 2 then Some (mongod (Sys.argv.(2) ^ "/large?directConnection=true"))
    else Option.map (fun _ -> Burrow_mongoc.Mongod.(with_ (fun server -> mongod (uri ~db:"large" server)))) (Burrow_mongoc.Mongod.find ())
  in
  let shown ms = Printf.sprintf (if ms < 1. then "%.4f" else if ms < 100. then "%.2f" else "%.0f") ms in
  Printf.printf "%d orders of %d users, milliseconds for one\n\n%-38s%12s%12s%12s%12s\n" orders users "" "Burrow" "heap, MB" "mongod" "times";
  let row name ms heap theirs =
    Printf.printf "%-38s%12s%12s" name (shown ms) heap;
    Option.iter (fun theirs -> Printf.printf "%12s%12.1f" (shown theirs) (theirs /. ms)) theirs;
    print_newline ()
  in
  List.iteri (fun n (name, (ms, heap)) -> row name ms (Printf.sprintf "%.0f" heap) (Option.map (fun (rows, _) -> fst (snd (List.nth rows n))) theirs)) ours;
  row "on disk, with the indexes, MB" (our_size /. 1e6) "" (Option.map (fun (_, size) -> size /. 1e6) theirs)
