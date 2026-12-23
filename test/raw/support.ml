include Hunt_unit
module L = Burrow_lmdb

let d = Bson.doc

let with_table f =
  let dir = Filename.temp_dir "burrow-raw" "" in
  let env = L.env_open dir ~map_size:(1 lsl 32) ~max_dbs:4 ~max_readers:10 ~syncs:false in
  let txn = Option.get (L.write env) in
  let table = Option.get (L.dbi_open txn "t" ~create:true) in
  Fun.protect (fun () -> f txn table) ~finally:(fun () ->
      L.abort txn;
      L.env_close env;
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Unix.rmdir dir)

let key n = Printf.sprintf "%06d" n
let how ?(each = 0) once : Scan.how = { once; each; whole = max_int }
let records ?(backwards = false) table ranges : Scan.part = { backwards; runs = [ { table; index = false; prefix = 0; ranges; values = [] } ]; certain = false }
let everything = { Scan.lo = ""; hi = None }

let all txn table ?test () =
  let scan = Scan.open_ txn ~records:table (how false) ~at_once:64 [ records table [ everything ] ] in
  let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan test ~most:max_int :: found) in
  let found = go [] in
  Scan.close scan;
  found

let show = Bson.to_string
let same = check_eq ~show ~equal:Bson.same
