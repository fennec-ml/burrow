(* Files that a disk or another program has damaged. Whatever is in them, who opens, reads or writes gets an answer or an error: the program
   does not end, does not write where it should not, and does not go round in a circle. Each file is looked at by another process, for as long
   as one of these is possible. *)
include Hunt_unit
open Whole

let check = Hunt_unit.check
let () = Burrow_text.install ()

let d = Bson.doc
let i = Bson.int
let s = Bson.str
let all = d []

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let read path = In_channel.with_open_bin path In_channel.input_all
let write path data = Out_channel.with_open_bin path (fun o -> Out_channel.output_string o data)
let kept = ref false
let home = lazy (let dir = Unix.realpath (Filename.temp_dir "burrow-damaged" "") in at_exit (fun () -> if not !kept then remove dir); dir)
let inside name = Filename.concat (Lazy.force home) name

(* ---- a database with a little of everything --------------------------------------------------------------------------------- *)

(* The long names of the documents make trees of three levels out of a few. Some have pages of their own, and some are gone again, so that there
   are lists of free pages. *)
let id n = s (Printf.sprintf "%04d%s" n (String.make 150 'n'))

let document n =
  d [ ("_id", id n); ("a", i (n * 7 mod 100)); ("tags", Bson.Array [ s (string_of_int (n mod 5)); i n ]); ("in", d [ ("b", i n); ("c", Bson.Float 1.5) ]);
      ("text", s (String.make (if n mod 37 = 0 then 9000 + n else n mod 90) 'x'));
      ("words", s (Printf.sprintf "The house number %d has %d windows, and a cat called cat%d" n (n mod 7) (n mod 30))) ]

let make dir =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:No_sync dir in
  Engine.keep_log db (Some Oplog.usual);
  let c = Engine.collection db "t" in
  let index name keys = Engine.ensure_index db c ~name ~keys:(d keys) ~unique:false ~sparse:false in
  index "a" [ ("a", i 1) ];
  index "tags" [ ("tags", i 1); ("a", i (-1)) ];
  index "words" [ ("words", s "text") ];
  let fields = d [ ("a", i 1); ("in.b", i 1); ("text", i 1) ] in
  Engine.ensure_index db c ~name:"columns" ~keys:(d [ ("$**", s "columnstore") ]) ~unique:false ~sparse:false ~options:[ ("wildcardProjection", fields) ];
  let some = !Catalog.some_notes in
  for k = 0 to 7 do
    (* the first half lies in blocks, and there are only notes of the others *)
    Catalog.some_notes := if k < 4 then 0 else some;
    ignore (Engine.insert_many db c (List.init 60 (fun n -> document ((60 * k) + n))))
  done;
  for n = 0 to 40 do ignore (Engine.remove db c (d [ ("_id", id (n * 11)) ])) done;
  Engine.close db

let whole = lazy (let dir = inside "whole" in make dir; read (Filename.concat dir "data.mdb"))

(* What is calculated where it lies: a time series in its buckets, and documents with arrays. *)
let make_series dir =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:No_sync dir in
  let series = Engine.collection db "s" and sales = Engine.collection db "t" in
  Engine.create_collection db series ~kind:(Kind.series ~meta:"m" "at") ();
  let measured n =
    let v = if n mod 50 = 7 then s "none" else Bson.Float (float_of_int (n * 37 mod 1000) /. 10.) in
    d ([ ("at", Bson.Date (Int64.of_int (n * 1000))); ("m", i (n mod 3)); ("v", v); ("n", i (n mod 11)) ] @ if n mod 5 = 0 then [ ("in", d [ ("w", i n) ]) ] else [])
  in
  let line n k = d [ ("of", s (Printf.sprintf "article %d" ((n + k) mod 9))); ("many", i k); ("price", Bson.Float (float_of_int (n + k) /. 4.)) ] in
  let sale n = d [ ("_id", i n); ("a", i (n mod 7)); ("b", i (n * 7919 mod 1000)); ("lines", Bson.Array (List.init (n mod 5) (line n))); ("text", s (String.make (n mod 60) 'x')) ] in
  ignore (Engine.insert_many db series (List.init 3000 measured));
  ignore (Engine.insert_many db sales (List.init 600 sale));
  Engine.ensure_index db sales ~name:"a" ~keys:(d [ ("a", i 1) ]) ~unique:false ~sparse:false;
  Engine.close db

let series = lazy (let dir = inside "series" in make_series dir; read (Filename.concat dir "data.mdb"))

(* ---- all that one can ask and do -------------------------------------------------------------------------------------------- *)

let may_raise = function
  | Store.Damaged | Codec.Malformed _ | Query.Refused.Refused _ | Engine.Other_format _ -> true
  | Burrow_lmdb.Error (n, _) -> List.mem n [ -30793 (* no file of LMDB *); -30794 (* one of another version *); -30782 (* the transaction has failed *) ]
  | _ -> false

(* What the child does is in a file, which tells it when the child cannot. *)
let doing dir = dir ^ "-doing"

let attempt ~may_raise dir what f =
  write (doing dir) what;
  match f () with _ -> () | exception e when may_raise e -> () | exception e -> fail (Printf.sprintf "%s: %s" what (Printexc.to_string e))

let calculate ~may_raise dir =
  let attempt what f = attempt ~may_raise dir what f in
  attempt "opening" @@ fun () ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:No_sync dir in
  let ask name what stages =
    let stages = List.map (fun (stage, spec) -> d [ (stage, spec) ]) stages in
    attempt (Printf.sprintf "%s: %s" name what) (fun () -> Engine.aggregate db (Engine.collection db name) stages)
  in
  let group ?(by = Bson.Null) outputs = ("$group", d (("_id", by) :: List.map (fun (name, how, spec) -> (name, d [ (how, spec) ])) outputs)) in
  let percentile v = d [ ("input", v); ("p", Bson.Array [ Bson.Float 0.5; Bson.Float 0.9 ]); ("method", s "approximate") ] in
  let ranked how v by = ("ranked", how, d [ ("n", i 3); ("sortBy", d [ (by, i (-1)) ]); ("output", s v) ]) in
  let sums v = [ ("n", "$sum", i 1); ("sum", "$sum", s v); ("mean", "$avg", s v); ("least", "$min", s v); ("off", "$stdDevPop", s v) ] in
  let between field lo hi = ("$match", d [ (field, d [ ("$gte", i lo); ("$lt", i hi) ]) ]) in
  ask "s" "all" [];
  ask "s" "sums" [ group ~by:(s "$m") (sums "$v") ];
  ask "s" "sums of some" [ between "v" 10 60; group ~by:(s "$n") (sums "$in.w") ];
  ask "s" "by the hour" [ group ~by:(d [ ("$dateTrunc", d [ ("date", s "$at"); ("unit", s "minute"); ("binSize", i 10) ]) ]) (sums "$v") ];
  ask "s" "the middle" [ group ~by:(s "$m") [ ("p", "$percentile", percentile (s "$v")); ranked "$topN" "$v" "v" ] ];
  ask "s" "the first and the last" [ group ~by:(s "$m") [ ("first", "$first", s "$v"); ("last", "$last", s "$v") ] ];
  ask "s" "in an order" [ ("$sort", d [ ("v", i 1); ("at", i 1) ]); ("$limit", i 50) ];
  let window output = ("$setWindowFields", d [ ("partitionBy", s "$m"); ("sortBy", d [ ("at", i 1) ]); ("output", d [ ("o", d output) ]) ]) in
  ask "s" "a mean that moves" [ between "n" 0 8; window [ ("$expMovingAvg", d [ ("input", s "$n"); ("N", i 5) ]) ]; group (sums "$o") ];
  ask "s" "sums so far" [ window [ ("$sum", s "$n"); ("window", d [ ("documents", Bson.Array [ i (-5); i 0 ]) ]) ]; group (sums "$o") ];
  let unwind = ("$unwind", s "$lines") in
  ask "t" "all" [];
  ask "t" "each line" [ unwind; group ~by:(s "$lines.of") (sums "$lines.price") ];
  ask "t" "each line of some" [ between "a" 1 5; unwind; between "lines.many" 1 3; group ~by:(s "$a") (sums "$lines.many") ];
  ask "t" "what each line costs" [ unwind; group [ ("sum", "$sum", d [ ("$multiply", Bson.Array [ s "$lines.many"; s "$lines.price" ]) ]) ] ];
  ask "t" "the middle" [ group ~by:(s "$a") [ ("m", "$median", d [ ("input", s "$b"); ("method", s "approximate") ]); ranked "$topN" "$text" "b" ] ];
  ask "t" "in an order" [ ("$sort", d [ ("b", i (-1)) ]); ("$limit", i 30) ];
  ask "t" "all in an order" [ ("$sort", d [ ("text", i 1); ("b", i 1) ]) ];
  ask "t" "how many of each" [ ("$sortByCount", s "$a") ];
  ask "t" "a few buckets" [ ("$bucketAuto", d [ ("groupBy", s "$b"); ("buckets", i 4) ]) ];
  ask "t" "others in groups" [ ("$lookup", d [ ("from", s "t"); ("localField", s "a"); ("foreignField", s "_id"); ("as", s "o") ]); group ~by:(s "$o.b") (sums "$b") ];
  attempt "a check of the series" (fun () -> Engine.check db (Engine.collection db "s"));
  attempt "the end" (fun () -> Engine.close db)

let use ~may_raise dir =
  Catalog.some_notes := 100;
  let attempt what f = attempt ~may_raise dir what f in
  attempt "opening" @@ fun () ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw ~durability:No_sync dir in
  let c = Engine.collection db "t" in
  let find ?sort ?skip ?limit selector () = Engine.find db c ?sort ?skip ?limit (d selector) in
  let between lo hi = d [ ("$gte", lo); ("$lt", hi) ] in
  attempt "all" (find []);
  attempt "all, backwards" (find ~sort:(d [ ("$natural", i (-1)) ]) []);
  attempt "by their ids" (fun () -> List.init 60 (fun n -> Engine.get db c (id (n * 8))));
  attempt "a range of ids" (find [ ("_id", between (id 100) (id 300)) ]);
  attempt "many ids" (find [ ("_id", d [ ("$in", Bson.Array (List.init 100 (fun n -> id (n * 5)))) ]) ]);
  attempt "an index" (fun () -> List.init 50 (fun n -> find [ ("a", i (2 * n)) ] ()));
  attempt "an index, backwards" (find ~sort:(d [ ("a", i (-1)) ]) ~limit:50 [ ("a", between (i 10) (i 70)) ]);
  attempt "an index of arrays" (find [ ("tags", s "3") ]);
  let search ?sort words = find ?sort ~limit:100 [ ("$text", d [ ("$search", s words) ]) ] in
  attempt "words" (search "windows cat7 -\"number 7\"");
  attempt "a phrase" (search "\"house number 12\" \"cats\"");
  attempt "the best of them" (search "cat3 cat4 house" ~sort:(d [ ("score", d [ ("$meta", s "textScore") ]) ]));
  attempt "some of it" (find ~skip:300 ~limit:3 []);
  attempt "a sort" (find ~sort:(d [ ("text", i 1); ("in", i (-1)) ]) []);
  attempt "a number" (fun () -> Engine.count db c (d [ ("a", between (i 5) (i 90)) ]));
  let group ?hint ?(those = all) by () =
    Engine.aggregate db c ?hint [ d [ ("$match", those) ]; d [ ("$group", d [ ("_id", by); ("n", d [ ("$sum", s "$in.b") ]) ]) ] ]
  in
  attempt "a group" (group (s "$a"));
  attempt "a group, by columns" (group ~hint:"columns" (s "$a"));
  attempt "a sum of some, by columns" (group ~hint:"columns" ~those:(d [ ("a", between (i 5) (i 90)) ]) Bson.Null);
  (* what is longer than a thousand bytes is not in a block, and the documents are asked *)
  attempt "a group by columns and documents" (group ~hint:"columns" (s "$text"));
  attempt "different values" (fun () -> Engine.distinct db c "a" all);
  let others local foreign = d [ ("$lookup", d [ ("from", s "t"); ("localField", s local); ("foreignField", s foreign); ("as", s "others") ]) ] in
  let twice = [ others "a" "a"; d [ ("$unwind", s "$others") ]; others "others._id" "_id" ] in
  attempt "what others there are" (fun () -> Engine.aggregate db c twice);
  attempt "what others there are, as bytes" (fun () -> Engine.aggregate_encoded db c twice);
  attempt "the log" (fun () -> Engine.oplog_read db ~after:(Engine.oplog_first db - 1) max_int);
  attempt "a check" (fun () -> Engine.check db c);
  attempt "the sizes" (fun () -> (Engine.sizes db c, Engine.usage db));
  attempt "a copy" (fun () -> Engine.backup db ~compact:true (dir ^ "-compact"));
  attempt "an observer" (fun () -> Engine.watch db c ignore);
  attempt "an insert" (fun () -> Engine.insert_many db c (List.init 30 (fun n -> document (1000 + n))));
  let anew = d [ ("$set", d [ ("a", i 77); ("text", s "new") ]) ] in
  attempt "an update" (fun () -> Engine.update db c ~multi:true ~upsert:false (d [ ("a", between (i 0) (i 30)) ]) anew);
  attempt "a removal" (fun () -> Engine.remove db c ~multi:true (d [ ("a", between (i 40) (i 100)) ]));
  attempt "more inserts" (fun () -> List.init 40 (fun n -> Engine.insert db c (document (2000 + n))));
  let or_not f x = try ignore (f x) with e when may_raise e -> () in
  attempt "several at once" (fun () -> Eio.Fiber.List.iter (or_not (fun n -> Engine.insert db c (document (3000 + n)))) (List.init 20 Fun.id));
  attempt "a transaction" (fun () ->
      let tx = Engine.begin_txn db in
      match
        or_not (Engine.part tx) (fun tx -> Engine.remove db ~tx c (d [ ("a", between (i 0) (i 50)) ]));
        Engine.insert db ~tx c (document 4000)
      with
      | _ -> Engine.commit_txn db tx
      | exception e -> Engine.abort_txn db tx; raise e);
  attempt "an index made anew" (fun () -> Engine.rebuild_indexes db c (fun spec -> spec.name = "a"));
  attempt "one index less" (fun () -> Engine.drop_index db c ~name:"tags");
  attempt "all again" (find []);
  attempt "none left" (fun () -> Engine.remove db c ~multi:true all);
  attempt "no collection" (fun () -> Engine.drop_collection db "t");
  attempt "the end" (fun () -> Engine.close db)

let page = 4096
let part = 16_384 (* of sync.mdb: what is shared, and two records *)

(* With what is beside the file: nothing of it is lost, and it goes on with the right time. *)
let go_on dir ~documents =
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw ->
  let db = Engine.open_ ~sw dir in
  if documents = 0 then Engine.keep_log db (Some Oplog.usual);
  let c = Engine.collection db "t" in
  ignore (Engine.insert db c (document documents));
  check "nothing is lost" (Engine.count db c all = documents + 1);
  check "nothing is from tomorrow" (float_of_int (fst (Clock.parts (Engine.oplog_last db).time)) < Unix.gettimeofday () +. 60.);
  Engine.close db;
  let data = read (Filename.concat dir "data.mdb") and sync = read (Filename.concat dir "sync.mdb") in
  let last = Int.max (meta data 0).id (meta data page).id in
  check "all of it is on the disk, as the file beside it says" (List.exists (fun record -> u64 sync (record + 8) = last) [ part; 2 * part ])

(* ---- damage ----------------------------------------------------------------------------------------------------------------------- *)

let set16 = Bytes.set_uint16_le
let set32 b at n = Bytes.set_int32_le b at (Int32.of_int n)
let set64 b at n = Bytes.set_int64_le b at (Int64.of_int n)

(* Where the entries of a page begin, and what is in them. *)
let nodes file p = let at = p * page in List.init (u16 file (at + 20) / 2) (fun k -> at + header + u16 file (at + header + (2 * k)))
let child file at = u16 file at lor (u16 file (at + 2) lsl 16) lor (u16 file (at + 4) lsl 32)
let key file at = String.sub file (at + 8) (u16 file (at + 6))
let data file at = at + 8 + ((u16 file (at + 6) + 1) land lnot 1)
let is_branch file p = u16 file ((p * page) + 18) = 1
let is_large file at = u16 file (at + 4) land 1 = 1
let lead b at p = set16 b at (p land 0xffff); set16 b (at + 2) (p lsr 16); set16 b (at + 4) 0

let rec pages_of file p = p :: (if is_branch file p then List.concat_map (fun at -> pages_of file (child file at)) (nodes file p) else [])

(* The parts of a file, and of the tree of one of its tables. There are few of them, so each of the two others is one page. *)
type parts = { file : string; newest : int; last : int; tables : int; free : int; root : int; branches : int list; leaves : int list; large : int list }

let parts file table =
  let a = meta file 0 and b = meta file page in
  let m = if a.id > b.id then a else b in
  let node = List.find (fun at -> String.starts_with ~prefix:table (key file at)) (nodes file m.main.root) in
  let root = (tree file (data file node)).root in
  let branches, leaves = List.partition (is_branch file) (pages_of file root) in
  { file; newest = (if a.id > b.id then header else page + header); last = m.last; tables = m.main.root; free = m.free.root; root; branches; leaves;
    large = List.concat_map (fun p -> List.filter (is_large file) (nodes file p)) leaves }

let middle l = List.nth l (List.length l / 2)
let branch t n = List.nth t.branches (Int.min n (List.length t.branches - 1))
let each_child change t b = List.iter (fun p -> List.iter (fun at -> change b at p) (nodes t.file p)) t.branches
let each_leaf change t b = List.iter (fun p -> change b (p * page)) t.leaves
let one_leaf change t b = change b (middle t.leaves * page)
let each_second change t b = List.iter (fun p -> Option.iter (change b) (List.nth_opt (nodes t.file p) 1)) t.leaves
let each_table change t b = List.iter (fun at -> change b (data t.file at)) (nodes t.file t.tables)
let each_list change t b = List.iter (fun at -> let at = data t.file at in change b at (u64 t.file at)) (nodes t.file t.free)
let newest change t b = change b t.newest
let both change _ b = change b header; change b (page + header)

let of_trees : (string * (parts -> bytes -> unit)) list =
  [ ("every branch leads to itself", each_child (fun b at p -> lead b at p));
    ("every branch leads to the root", fun t -> each_child (fun b at _ -> lead b at t.root) t);
    ("every branch leads to one leaf", fun t -> each_child (fun b at _ -> lead b at (middle t.leaves)) t);
    ("one entry of a branch leads to a branch", fun t b -> lead b (middle (nodes t.file (branch t 1))) (branch t 2));
    ("one entry of the root leads to a leaf", fun t b -> lead b (middle (nodes t.file t.root)) (middle t.leaves));
    ("two entries lead to the same leaf", fun t b -> match nodes t.file (branch t 1) with a :: other :: _ -> lead b other (child t.file a) | _ -> ());
    ("branches lead to the first page of the file", each_child (fun b at _ -> lead b at 0));
    ("branches lead behind the last page", fun t -> each_child (fun b at _ -> lead b at (t.last + 10)) t);
    ("branches lead far behind the last page", each_child (fun b at _ -> lead b at 0x7fffffff));
    ("branches lead to the tables", fun t -> each_child (fun b at _ -> lead b at t.tables) t);
    ("branches lead to the lists of free pages", fun t -> each_child (fun b at _ -> lead b at t.free) t);
    ("leaves say they are branches", each_leaf (fun b at -> set16 b (at + 18) 1));
    ("branches say they are leaves", fun t b -> List.iter (fun p -> set16 b ((p * page) + 18) 2) t.branches);
    ("one leaf says it is a branch", one_leaf (fun b at -> set16 b (at + 18) 1));
    ("one leaf says it is nothing", one_leaf (fun b at -> set16 b (at + 18) 0));
    ("a leaf with too many entries", one_leaf (fun b at -> set16 b (at + 20) 4000));
    ("a leaf with an odd length", one_leaf (fun b at -> set16 b (at + 20) 0xffff));
    ("a leaf with none", one_leaf (fun b at -> set16 b (at + 20) 0));
    ("a leaf whose entries begin in its head", one_leaf (fun b at -> set16 b (at + 22) 0));
    ("a leaf whose entries begin behind it", one_leaf (fun b at -> set16 b (at + 22) 0xfff0));
    ("an entry outside of its page", one_leaf (fun b at -> set16 b (at + header + 2) 0xfff0));
    ("an entry at an odd place", one_leaf (fun b at -> set16 b (at + header) (Bytes.get_uint16_le b (at + header) + 1)));
    ("two entries at the same place", one_leaf (fun b at -> set16 b (at + header) (Bytes.get_uint16_le b (at + header + 2))));
    ("a key that is longer than its page", each_second (fun b at -> set16 b (at + 6) 0xffff));
    ("a key that is a little too long", each_second (fun b at -> set16 b (at + 6) (Bytes.get_uint16_le b (at + 6) + 40)));
    ("no key", each_second (fun b at -> set16 b (at + 6) 0));
    ("a value that is longer than its page", each_second (fun b at -> set32 b at 0x0fffffff));
    ("a value that is a little too long", each_second (fun b at -> set16 b at (Bytes.get_uint16_le b at + 300)));
    ("entries that say they are tables", each_second (fun b at -> set16 b (at + 4) 2));
    ("entries that say they are many", each_second (fun b at -> set16 b (at + 4) 4));
    ("entries that say they have pages of their own", each_second (fun b at -> set16 b (at + 4) 1));
    ("pages from the future", each_leaf (fun b at -> set64 b (at + 8) max_int));
    ("pages with another number", each_leaf (fun b at -> set64 b at 17)) ]

let of_files : (string * (parts -> bytes -> unit)) list =
  [ ("branches lead to a page of a large document", fun t -> each_child (fun b at _ -> lead b at (u64 t.file (data t.file (List.hd t.large)))) t);
    ("a large document elsewhere", fun t b -> set64 b (data t.file (List.hd t.large)) t.last);
    ("a large document in a leaf", fun t b -> set64 b (data t.file (List.hd t.large)) (middle t.leaves));
    ("a large document behind the last page", fun t b -> set64 b (data t.file (List.hd t.large)) (t.last + 5));
    ("a large document of very many pages", fun t b -> set64 b (data t.file (List.hd t.large) + 16) 0x3fffffffffff);
    ("a large document of no pages", fun t b -> set64 b (data t.file (List.hd t.large) + 16) 0);
    ("a large document that is larger than its pages", fun t b -> set32 b (List.hd t.large) 0x7fffffff);
    ("large documents whose pages say that they are many", fun t b ->
      List.iter (fun at -> set32 b ((u64 t.file (data t.file at) * page) + 20) 0x7fffffff) t.large);
    ("every large document is the first of them", fun t b ->
      List.iter (fun at -> Bytes.blit_string t.file (data t.file (List.hd t.large)) b (data t.file at) 24) t.large);
    ("tables of another kind", each_table (fun b at -> set16 b (at + 4) 4));
    ("tables that begin at the first page", each_table (fun b at -> set64 b (at + 40) 0));
    ("tables that begin at the second page", each_table (fun b at -> set64 b (at + 40) 1));
    ("tables that begin behind the last page", each_table (fun b at -> set64 b (at + 40) 0x7fffffffffff));
    ("tables that all begin at one page", fun t -> each_table (fun b at -> set64 b (at + 40) t.root) t);
    ("tables without a depth", each_table (fun b at -> set16 b (at + 6) 0));
    ("tables of a great depth", each_table (fun b at -> set16 b (at + 6) 0xffff));
    ("tables with very many entries", each_table (fun b at -> set64 b (at + 32) max_int));
    ("tables that are cut off", fun t b -> List.iter (fun at -> set16 b at 20) (nodes t.file t.tables));
    ("lists of free pages that are too long", each_list (fun b at _ -> set64 b at 0x7fffffff));
    ("lists of free pages longer than any", each_list (fun b at _ -> set64 b at (-1)));
    ("free pages behind the last one", each_list (fun b at n -> if n > 0 then set64 b (at + 8) (1 lsl 40)));
    ("free pages that are the first of the file", each_list (fun b at n -> if n > 0 then set64 b (at + (8 * n)) 0));
    ("free pages that are twice in a list", each_list (fun b at n -> if n > 1 then set64 b (at + 16) (Int64.to_int (Bytes.get_int64_le b (at + 8)))));
    ("a page that is free in every list", fun t -> each_list (fun b at n -> if n > 0 then (set64 b at 1; set64 b (at + 8) (t.last - 1))) t);
    ("free pages that are in use", fun t ->
      let used = List.sort (fun a b -> Int.compare b a) t.leaves in
      each_list (fun b at n -> List.iteri (fun k p -> if k < n then set64 b (at + (8 * (k + 1))) p) used) t);
    ("pages without a size", both (fun b at -> set32 b (at + 24) 0));
    ("pages of an odd size", both (fun b at -> set32 b (at + 24) 4097));
    ("pages of twice the size", both (fun b at -> set32 b (at + 24) 8192));
    ("gigantic pages", both (fun b at -> set32 b (at + 24) 0x40000000));
    ("one of the first two pages says another size", newest (fun b at -> set32 b (at + 24) 0));
    ("more pages than there can be", newest (fun b at -> set64 b (at + 120) max_int));
    ("very many more pages than there are", fun t -> newest (fun b at -> set64 b (at + 120) (t.last + (1 lsl 24))) t);
    ("a few more pages than there are", fun t -> newest (fun b at -> set64 b (at + 120) (t.last + 100)) t);
    ("fewer pages than there are", newest (fun b at -> set64 b (at + 120) 10));
    ("no transaction was the last", newest (fun b at -> set64 b (at + 128) (-1)));
    ("the tables begin at the first page", newest (fun b at -> set64 b (at + 72 + 40) 0));
    ("the tables begin elsewhere", fun t -> newest (fun b at -> set64 b (at + 72 + 40) (middle t.leaves)) t);
    ("the tables begin far away", newest (fun b at -> set64 b (at + 72 + 40) 0x7fffffffffff));
    ("the free ones begin elsewhere", fun t -> newest (fun b at -> set64 b (at + 24 + 40) (middle t.leaves)) t);
    ("the free ones begin at the first page", newest (fun b at -> set64 b (at + 24 + 40) 1));
    ("the tables have other flags", newest (fun b at -> set16 b (at + 72 + 4) 0x14));
    ("the free ones have other flags", newest (fun b at -> set16 b (at + 24 + 4) 0));
    ("the file says that it is encrypted", both (fun b at -> set16 b (at + 24 + 4) 0x2000)) ]

(* where the file ends *)
let cuts file = [ 0; 1; 100; page; page + 100; 2 * page; 3 * page; String.length file / 2; String.length file - 100; String.length file - page ]

(* ---- the other process ------------------------------------------------------------------------------------------------------------- *)

let spawn what dir =
  let env = Array.append (Unix.environment ()) [| Printf.sprintf "BURROW_CHILD=%s:%s" what dir |] in
  Unix.create_process_env Sys.executable_name [| Sys.executable_name |] env Unix.stdin Unix.stdout Unix.stderr

let rec status pid = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> status pid

(* how it ended *)
let ended pid =
  match status pid with
  | WEXITED 0 -> None
  | WEXITED n -> Some (Printf.sprintf "it ended with %d" n)
  | WSIGNALED n when n = Sys.sigalrm -> Some "it did not end"
  | WSIGNALED n when n = Sys.sigsegv || n = Sys.sigbus -> Some "it read or wrote where there is nothing"
  | WSIGNALED n when n = Sys.sigabrt -> Some "it gave up"
  | WSIGNALED n | WSTOPPED n -> Some (Printf.sprintf "signal %d" n)

(* HUNT_KEEP_FAILED=1 keeps the files that something goes wrong with, as they were. *)
let used ?(as_ = "use") data =
  let dir = inside "damaged" in
  Unix.mkdir dir 0o700;
  write (Filename.concat dir "data.mdb") data;
  let how = Option.map (fun how -> Printf.sprintf "%s: %s" (read (doing dir)) how) (ended (spawn as_ dir)) in
  List.iter (fun path -> if Sys.file_exists path then remove path) [ dir; dir ^ "-compact"; doing dir ];
  let keep how =
    let kept_in = Filename.temp_file ~temp_dir:(Lazy.force home) "wrong" ".mdb" in
    write kept_in data;
    kept := true;
    Printf.sprintf "%s, with %s" how kept_in
  in
  if Env.on "HUNT_KEEP_FAILED" then Option.map keep how else how

let none_wrong of_one cases =
  let wrong = List.filter_map (fun (name, case) -> Option.map (fun how -> Printf.sprintf "%s: %s" name how) (of_one case)) cases in
  if wrong <> [] then fail (String.concat "\n" wrong)

let check_all ?as_ = none_wrong (fun data -> used ?as_ (data ()))

(* ---- the tests --------------------------------------------------------------------------------------------------------------------- *)

let%test_unit "a file with nothing wrong in it: all can be done" =
  Option.iter fail (used ~as_:"use_whole" (Lazy.force whole))

let%test_unit "a file with something wrong in it" =
  let file = Lazy.force whole in
  let damaged t (name, damage) = (name, fun () -> let b = Bytes.of_string file in damage t b; Bytes.unsafe_to_string b) in
  let in_tree table = let t = parts file table in List.map (fun (name, damage) -> damaged t (Printf.sprintf "in %s, %s" table name, damage)) of_trees in
  check_all (List.map (damaged (parts file "documents")) of_files @ List.concat_map in_tree [ "documents"; "entries:2"; "entries:3"; "entries:4"; "_oplog" ])

let%test_unit "a file that ends too early" =
  let file = Lazy.force whole in
  check_all (List.map (fun n -> (Printf.sprintf "after %d of %d bytes" n (String.length file), fun () -> String.sub file 0 n)) (cuts file))

(* It says what of the file is on the disk, and is what processes share that have the file open. *)
let of_sync_file =
  let shared = 80 (* behind the name of the run of the system *) in
  let fill from until b = Bytes.fill b from (until - from) '\xff'; b in
  let noise seed b =
    let rand = Random.State.make [| seed |] in
    for at = shared to 255 do Bytes.set b at (Char.chr (Random.State.int rand 256)) done;
    b
  in
  let flip at b = Bytes.set b at (Char.chr (Char.code (Bytes.get b at) lxor 1)); b in
  [ ("nothing", Fun.id);
    ("it is empty", fun _ -> Bytes.empty);
    ("it is short", fun b -> Bytes.sub b 0 100);
    ("it has zeros", fun b -> Bytes.make (Bytes.length b) '\000');
    ("all bits of it are set", fun b -> fill 0 (Bytes.length b) b);
    ("all bits are set of what is shared", fill shared 256);
    ("another run", fill 0 shared);
    ("the first record", flip (part + 20));
    ("the second record", flip ((2 * part) + 20));
    ("both records", fun b -> flip (part + 20) (flip ((2 * part) + 20) b)) ]
  @ List.init 8 (fun seed -> (Printf.sprintf "noise %d" seed, noise seed))

let%test_unit "something wrong beside the file" =
  let dir = inside "beside" in
  let path = Filename.concat dir "sync.mdb" and documents = ref 0 in
  let goes_on () = let how = ended (spawn (Printf.sprintf "go_on:%d" !documents) dir) in incr documents; how in
  none_wrong goes_on [ ("at first", ()) ];
  none_wrong (fun damage -> write path (Bytes.unsafe_to_string (damage (Bytes.of_string (read path)))); goes_on ()) of_sync_file;
  ignore (Whole.check dir)

(* the first two pages, those that lead to all others, and those that say what they are *)
let first_pages file =
  let t = parts file "meta" and above table = let t = parts file table in t.root :: t.branches in
  0 :: 1 :: t.tables :: t.free :: List.concat_map above [ "meta"; "_oplog"; "documents"; "entries:2"; "entries:3"; "entries:4" ]

(* those of one table that have entries, and what is too large for them *)
let pages_with_entries file table =
  let t = parts file table in
  let of_large at = let first = u64 file (data file at) in List.init (u64 file (data file at + 16)) (( + ) first) in
  t.leaves @ List.concat_map of_large t.large

(* What a disk does: a bit is another one, a sector was lost or never written, a page went to the place of another one. *)
let at_random ~first seed file () =
  let rand = Random.State.make [| seed |] and b = Bytes.of_string file in
  let below n = Random.State.int rand n in
  let any_page () = if below 2 = 0 then List.nth first (below (List.length first)) else 2 + below ((String.length file / page) - 2) in
  let flip at = Bytes.set b at (Char.chr (Char.code (Bytes.get b at) lxor (1 lsl below 8))) in
  let sector () = (any_page () * page) + (512 * below 8) in
  (match below 6 with
   | 0 -> flip ((any_page () * page) + below page)
   | 1 -> for _ = 0 to below 8 do flip ((any_page () * page) + below 200) done (* where the head of a page is *)
   | 2 -> for _ = 0 to below 200 do flip ((any_page () * page) + below page) done
   | 3 -> Bytes.fill b (sector ()) 512 '\000'
   | 4 -> let at = sector () in for k = at to at + 511 do Bytes.set b k (Char.chr (below 256)) done
   | _ -> Bytes.blit b (any_page () * page) b (any_page () * page) page);
  Bytes.unsafe_to_string b

let opened_with damage f =
  let file = Lazy.force whole and dir = inside "spoilt" in
  let b = Bytes.of_string file in
  List.iter (fun (table, change) -> change (parts file table) b) damage;
  Unix.mkdir dir 0o700;
  write (Filename.concat dir "data.mdb") (Bytes.unsafe_to_string b);
  Fun.protect ~finally:(fun () -> remove dir) @@ fun () ->
  Eio_main.run @@ fun _ ->
  Eio.Switch.run @@ fun sw -> f (Engine.open_ ~sw ~durability:No_sync dir)

(* one leaf of each of these tables is not a page any more *)
let no_page = one_leaf (fun b at -> set16 b (at + 20) 4000)
let opened_without tables = opened_with (List.map (fun table -> (table, no_page)) tables)

(* the documents of a compact copy, in which no page is lost any more *)
let copied db =
  let dir = inside "copied" in
  Engine.backup db ~compact:true dir;
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> List.map (fun (name, docs) -> (name, List.length docs)) (snd (Whole.check dir)))

let is_sound db name = Check.is_sound (Engine.check db (Engine.collection db name))
let with_a db = Engine.count db (Engine.collection db "t") (d [ ("a", i 7) ])
let with_words db = Engine.count db (Engine.collection db "t") (d [ ("$text", d [ ("$search", s "houses") ]) ])

let%test_unit "damaged indexes are told, and made anew" =
  opened_without [ "entries:1"; "entries:3"; "entries:4" ] @@ fun db ->
  let c = Engine.collection db "t" in
  let found = Engine.check db c in
  let is_wrong (spec : Query.Key.spec) = List.exists (fun (i : Check.index) -> i.spec.name = spec.name && i.wrong <> []) found.indexes in
  check "all documents are read" (found.documents = Engine.count db c all && found.unreadable = 0);
  let which = List.map (fun (i : Check.index) -> (i.spec.name, i.wrong <> [])) found.indexes in
  check "three are wrong" (which = [ ("a", true); ("columns", true); ("tags", false); ("words", true) ]);
  check_raises "and cannot be used" (( = ) Store.Damaged) (fun () -> List.init 100 (fun n -> Engine.find db c (d [ ("a", i n) ])));
  Engine.rebuild_indexes db c is_wrong;
  let expected = List.length (List.filter (fun n -> n * 7 mod 100 = 7 && not (n mod 11 = 0 && n <= 440)) (List.init 480 Fun.id)) in
  check "all is well" (is_sound db "t" && with_a db = expected && with_words db = Engine.count db c all);
  check "and in a compact copy" (copied db = [ ("t", Engine.count db c all) ])

let%test_unit "a damaged collection is told, and dropped" =
  opened_without [ "documents:1" ] @@ fun db ->
  let c = Engine.collection db "t" and other = Engine.collection db "other" in
  ignore (Engine.insert db other (document 1));
  let found = Engine.check db c in
  check "some documents are not read" (found.documents > 0 && found.unreadable > 0 && found.documents + found.unreadable = Engine.count db c all);
  check_raises "nor by others" (( = ) Store.Damaged) (fun () -> Engine.find db c all);
  Engine.drop_collection db "t";
  check "the other one stays" (is_sound db "other" && Engine.collection_names db = [ "other" ]);
  check "and in a compact copy" (copied db = [ ("other", 1) ])

let%test_unit "who observes a damaged collection hears that it is gone" =
  let no_document t b = set32 b (data t.file (List.hd (nodes t.file (List.nth t.leaves (List.length t.leaves - 2))))) 3 in
  opened_with [ ("documents:1", no_page); ("documents:1", no_document) ] @@ fun db ->
  let c = Engine.collection db "t" in
  let follow lo hi =
    let selector = d [ ("_id", d [ ("$gte", id lo); ("$lt", id hi) ]) ] and shown = Hashtbl.create 64 and counted = ref 0 in
    let added id _ = Hashtbl.replace shown id () and removed = Hashtbl.remove shown in
    ignore (Engine.observe db c (Backend.query ~selector ()) (Observer.by_fields ~added ~changed:(fun _ _ _ -> ()) ~removed) : unit -> unit);
    ignore (Engine.observe_count db c selector (( := ) counted) : unit -> unit);
    fun what expected ->
      let heard, told = Eio.Promise.create () in
      Engine.fence c (Eio.Promise.resolve told);
      Eio.Promise.await heard;
      check_eq what ~show:(fun (a, b) -> Printf.sprintf "%d, %d counted" a b) ~expected:(expected, expected) ~got:(Hashtbl.length shown, !counted)
  in
  let first = follow 1 11 and last = follow 470 480 in
  first "the first ones" 10; last "the last ones" 10;
  Engine.drop_collection db "t";
  first "the first ones are gone" 0; last "and the last ones" 0;
  ignore (Engine.insert_many db c [ document 5; document 475 ]);
  first "a new one" 1; last "another new one" 1

let number name usual = Option.fold ~none:usual ~some:int_of_string (Sys.getenv_opt name)

let random_damage ?as_ ?(file = whole) pages =
  let file = Lazy.force file and seed = number "BURROW_SEED" 1 in
  let first = pages file in
  let case k = let seed = seed + k in (Printf.sprintf "BURROW_SEED=%d BURROW_ROUNDS=1" seed, at_random ~first seed file) in
  check_all ?as_ (List.init (number "BURROW_ROUNDS" 50) case)

let%test_unit "random damage" = random_damage first_pages

(* its blocks are read by C that trusts none of their numbers *)
let%test_unit "random damage in an index of columns" = random_damage (fun file -> pages_with_entries file "entries:4")

let%test_unit "random damage in what is calculated where it lies" =
  Option.iter fail (used ~as_:"calculate_whole" (Lazy.force series));
  random_damage ~as_:"calculate" ~file:series (fun file -> List.concat_map (pages_with_entries file) [ "documents:1"; "documents:2" ])

(* longer than the slowest machine takes *)
let patience = 120

let child what =
  ignore (Unix.alarm patience);
  match String.split_on_char ':' what with
  | [ "use"; dir ] -> use ~may_raise dir
  | [ "use_whole"; dir ] -> use ~may_raise:(fun _ -> false) dir
  | [ "calculate"; dir ] -> calculate ~may_raise dir
  | [ "calculate_whole"; dir ] -> calculate ~may_raise:(fun _ -> false) dir
  | [ "go_on"; documents; dir ] -> go_on dir ~documents:(int_of_string documents)
  | _ -> exit 2

let () = match Sys.getenv_opt "BURROW_CHILD" with Some what -> child what | None -> exit (run ())
