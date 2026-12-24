include Hunt_unit
module L = Burrow_lmdb

let d = Bson.doc
let () = Burrow_system.install ()

(* What texts can go by. In Czech ch is a letter, in French of Canada the last accent counts first, and in Danish capitals come first. Numbers can go
   by their value, and small and capital can have a level of their own. *)
let collation ?(more = []) locale strength = Some (d ([ ("locale", Bson.str locale); ("strength", Bson.int strength) ] @ more))
let collations =
  let yes name = [ (name, Bson.bool true) ] in
  [ collation "en" 1; collation "en" 2; collation "de" 3; collation "cs" 2; collation "fr_CA" 2; collation "da" 3; collation "en" 2 ~more:(yes "numericOrdering");
    collation "en" 1 ~more:(yes "caseLevel") ]

(* C does nothing with a fourth level. *)
let for_ocaml = collation "en" 4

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
let nowhere_inside = List.map (fun range -> (range, false))
let records ?(backwards = false) table ranges : Scan.part =
  { backwards; runs = [ { table; index = false; prefix = 0; ranges = nowhere_inside ranges; values = []; inside = []; turns = [] } ]; certain = false; key = None }
let everything = { Scan.lo = ""; hi = None }

(* gives an index these entries, which say no more than where their documents are and which of them have several *)
let put_entries txn index entries =
  let times = Hashtbl.create 100 and spec = Query.Key.spec ~name:"i" (d [ ("a", Bson.int 1) ]) in
  List.iter (fun (_, id) -> Hashtbl.add times id ()) entries;
  let beside id = Beside.of_document spec Numbers ~id ~several:(List.compare_length_with (Hashtbl.find_all times id) 1 > 0) ~cut:false (d []) in
  List.iter (fun (values, id) -> L.put txn index (values ^ id) (beside id)) entries

let all txn table ?test () =
  let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ records table [ everything ] ] in
  let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan test ~most:max_int :: found) in
  let found = go [] in
  Scan.close scan;
  found

(* So many of a sort that has taken in everything, but for the first ones. If there are [others] it is they who say of those that are not sure whether they count,
   and then nobody can pass over the first ones without a look. *)
let those_of ?others sort test ~skip ~limit =
  let counts = match others with Some matches -> List.filter (fun (raw : Raw.t) -> raw.sure || matches raw) | None -> Fun.id in
  let rec go skip limit found =
    if limit = 0 || Sort.at_end sort then List.concat (List.rev found)
    else if skip > 0 && others = None then go (skip - Sort.skip sort ~most:skip) limit found
    else
      let batch = counts (Sort.next sort test ~most:(Query.Num.sum skip limit) ?steps:(if Random.int 3 = 0 then Some (1 + Random.int 99) else None)) in
      let some = List.filteri (fun i _ -> i >= skip) batch in
      go (Int.max 0 (skip - List.length batch)) (if limit = max_int then limit else limit - List.length some) (some :: found)
  in
  go skip limit []

(* what some steps through these entries of an index say of them *)
let trial txn index ?(backwards = false) ~steps range values =
  let run : Scan.run = { table = index; index = true; prefix = 0; ranges = [ (range, false) ]; values; inside = []; turns = [] } in
  let scan = Scan.open_ txn ~records:index (how Never) ~at_once:0 [ { backwards; runs = [ run ]; certain = true; key = None } ] in
  let found = Scan.try_ scan ~steps in
  Scan.close scan;
  found

(* A calculation of all that a scan leads to, which can have found the first ones before. *)
let follow ?helpers ?test t scan =
  let begun = Random.bool () in
  if begun then Scan.fill scan test ~steps:(Random.int 100) ~most:(Random.int 20);
  Calculate.follow ?helpers ~begun t scan

(* what comes of a calculation, and of one of single values: they are gone when the next ones come *)
let documents_of t = List.of_seq (Seq.concat_map (fun raws -> List.to_seq (List.map Raw.decode raws)) (Calculate.documents t))
let ids = List.map (function Bson.Document [ ("_id", v) ] -> v | doc -> fail ("not an _id alone: " ^ Bson.to_string doc))

(* the group that a pipeline begins with, and a calculation of one with nothing before it that only OCaml can do *)
let group_of pipeline = Option.map (fun (_, by, _) -> by) (Query.Aggregate.grouping pipeline)
let of_group ?collation ?test ?front by = Option.get (Query.Calculation.of_grouping ?collation ?test ?front by)

let show = Bson.to_string
let same = check_eq ~show ~equal:Bson.same
