include Hunt_unit
module L = Burrow_lmdb

let d = Bson.doc
let () = Burrow_system.install ()

(* What texts can go by. English and German have an order that C knows, Czech one where ch is a letter, and numbers in texts are for OCaml. *)
let collations =
  let collation locale strength more = Some (d ([ ("locale", Bson.str locale); ("strength", Bson.int strength) ] @ more)) in
  [ collation "en" 1 []; collation "en" 2 []; collation "de" 3 []; collation "cs" 2 []; collation "en" 2 [ ("numericOrdering", Bson.bool true) ] ]

let vars collation = Query.Vars.make ?collation []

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
let how ?(each = 0) once : Scan.how = { once; each; nulls = 0; whole = max_int }
let records ?(backwards = false) table ranges : Scan.part = { backwards; runs = [ { table; index = false; prefix = 0; ranges; values = [] } ]; certain = false }
let everything = { Scan.lo = ""; hi = None }

let all txn table ?test () =
  let scan = Scan.open_ txn ~records:table (how false) ~at_once:64 [ records table [ everything ] ] in
  let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan test ~most:max_int :: found) in
  let found = go [] in
  Scan.close scan;
  found

(* what some steps through these entries of an index say of them *)
let trial txn index ?(backwards = false) ~steps range values =
  let run : Scan.run = { table = index; index = true; prefix = 0; ranges = [ range ]; values } in
  let scan = Scan.open_ txn ~records:index (how false) ~at_once:0 [ { backwards; runs = [ run ]; certain = true } ] in
  let found = Scan.try_ scan ~steps in
  Scan.close scan;
  found

let show = Bson.to_string
let same = check_eq ~show ~equal:Bson.same
