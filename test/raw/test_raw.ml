(* What the C in lib/raw says is what the OCaml in lib/core says: of any document, and any selector. *)
open Hunt_unit
module L = Burrow_lmdb

let with_table f =
  let dir = Filename.temp_dir "burrow-raw" "" in
  let env = L.env_open dir ~flags:(L.no_sync lor L.no_tls) ~map_size:(Int64.shift_left 1L 32) ~max_dbs:4 ~max_readers:10 in
  let txn = L.txn_begin env ~read_only:false in
  let table = Option.get (L.dbi_open txn "t" ~create:true) in
  Fun.protect (fun () -> f txn table) ~finally:(fun () ->
      L.txn_abort txn;
      L.env_close env;
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Unix.rmdir dir)

let key n = Printf.sprintf "%06d" n
let everything table : Scan.part = { table; entries = false; backwards = false; runs = [ { prefix = 0; ranges = [ { lo = ""; hi = None } ] } ] }

let all txn table ?test () =
  let scan = Scan.open_ txn ~records:table ~once:false ~at_once:64 [ everything table ] in
  let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan test ~most:max_int :: found) in
  let found = go [] in
  Scan.close scan;
  found

let show = Bson.to_string
let same = check_eq ~show ~equal:Bson.same

let%test_unit "documents are decoded alike" =
  Random.init 1;
  with_table (fun txn table ->
      let docs = List.init 5000 (fun _ -> Random_bson.document 4) in
      List.iteri (fun n d -> L.put txn table (key n) (Codec.encode d)) docs;
      let found = all txn table () in
      check_eq "how many" ~show:string_of_int ~expected:5000 ~got:(List.length found);
      List.iteri
        (fun n (doc, raw) ->
          let bytes = Codec.encode doc in
          let expected = Codec.decode bytes in
          check "key" (Raw.key raw = key n);
          check "bytes" (Raw.document raw = bytes);
          same "whole" ~expected ~got:(Raw.decode raw);
          same "from a string" ~expected ~got:(Raw.decode_string bytes);
          let wanted = [ "a"; "k"; "eighty88" ] in
          same "in part" ~expected:(Codec.decode_fields wanted bytes) ~got:(Raw.decode ~only:wanted raw))
        (List.combine docs found))

let%test_unit "selectors say the same [budget 10s: it asks a million times]" =
  Random.init 2;
  let unsure = ref 0 and asked = ref 0 in
  with_table (fun txn table ->
      for _ = 1 to 200 do
        L.clear txn table;
        let docs = List.init 50 (fun _ -> Random_bson.document 3) in
        List.iteri (fun n d -> L.put txn table (key n) (Codec.encode d)) docs;
        let docs = List.map Raw.decode (all txn table ()) in
        for _ = 1 to 100 do
          let selector = Random_bson.selector 2 in
          match Query.Matcher.compile selector with
          | exception Query.Refused.Refused _ -> ()
          | m ->
            let found = Hashtbl.create 50 in
            List.iter (fun (r : Raw.t) -> Hashtbl.replace found (Raw.key r) r.sure) (all txn table ~test:(Query.Matcher.test m) ());
            List.iteri
              (fun n doc ->
                incr asked;
                let expected = Query.Matcher.matches m doc in
                match Hashtbl.find_opt found (key n) with
                | Some false -> incr unsure
                | verdict -> if expected <> (verdict = Some true) then fail (Printf.sprintf "%s of %s is %b" (show selector) (show doc) expected))
              docs
        done
      done);
  check (Printf.sprintf "%d of %d left to OCaml" !unsure !asked) (!unsure * 10 < !asked)

(* ranges of keys that are asked in any way, against a list *)
let%test_unit "scans" =
  Random.init 3;
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "i" ~create:true) in
      let keys = List.init 700 key in
      List.iter (fun k -> L.put txn table k (Codec.encode (Bson.doc [ ("k", Bson.str k) ]))) keys;
      (* an entry of the index: a letter, a number, and the key of a document, which may be gone *)
      let entries = List.sort_uniq compare (List.init 900 (fun _ -> Printf.sprintf "%c%02d%s" (Random_bson.pick [ 'a'; 'b'; 'c' ]) (Random.int 30) (key (Random.int 750)))) in
      let id e = String.sub e 3 6 in
      List.iter (fun e -> L.put txn index e (id e)) entries;
      let without_first_letter e = String.sub e 1 (String.length e - 1) in
      for _ = 1 to 3000 do
        let backwards = Random.bool () and once = Random.bool () in
        let turned l = if backwards then List.rev l else l in
        let run letter : Scan.run =
          let bound () = Printf.sprintf "%c%02d" letter (Random.int 32) in
          let points = List.sort_uniq compare (List.init (2 * (1 + Random.int 3)) (fun _ -> bound ())) in
          let rec ranges : string list -> Scan.range list = function lo :: hi :: rest -> { lo; hi = Some hi } :: ranges rest | _ -> [] in
          let whole : Scan.range = { lo = String.make 1 letter; hi = Some (String.make 1 (Char.chr (Char.code letter + 1))) } in
          { prefix = 1; ranges = turned (if Random.int 3 = 0 then [ whole ] else ranges points) }
        in
        let letters = List.filter (fun _ -> Random.int 3 > 0) [ 'a'; 'b'; 'c' ] in
        let part : Scan.part = { table = index; entries = true; backwards; runs = List.map run letters } in
        (* records by their keys, of which some are gone *)
        let wanted = turned (List.sort_uniq compare (List.init (Random.int 90) (fun _ -> key (Random.int 800)))) in
        let single = { (everything table) with backwards; runs = [ { prefix = 0; ranges = List.map (fun k : Scan.range -> { lo = k; hi = Some (k ^ "\000") }) wanted } ] } in
        let parts = part :: (match Random.int 6 with 0 -> [ everything table ] | 1 | 2 -> [ single ] | _ -> []) in
        let inside (r : Scan.range) e = e >= r.lo && match r.hi with None -> true | Some hi -> e < hi in
        let ids_of (p : Scan.part) =
          if p == single then List.filter (fun k -> List.mem k keys) wanted
          else if not p.entries then keys
          else
            List.concat_map (fun (r : Scan.run) -> List.concat_map (fun range -> List.filter (inside range) entries) r.ranges) p.runs
            |> List.sort (fun a b -> compare (without_first_letter a, a) (without_first_letter b, b))
            |> turned |> List.map id
            |> List.filter (fun id -> List.mem id keys)
        in
        let expected = List.concat_map ids_of parts in
        let expected = if once then List.rev (List.fold_left (fun l id -> if List.mem id l then l else id :: l) [] expected) else expected in
        let skip = if Random.bool () then 0 else Random.int 40 in
        let scan = Scan.open_ txn ~records:table ~once ~at_once:(1 + Random.int 70) parts in
        let rec pass n = if n > 0 && not (Scan.at_end scan) then pass (n - Scan.skip scan ~most:n) in
        let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan None ~most:(1 + Random.int 100) :: found) in
        (* what is passed over is not looked up, so it can be one that is gone *)
        if skip = 0 || List.for_all (fun e -> List.mem (id e) keys) entries then pass skip;
        let found = List.map Raw.key (go []) in
        Scan.close scan;
        let sorted l = if List.length letters > 1 then List.sort compare l else l in
        if sorted found <> sorted expected then
          fail (Printf.sprintf "%d found, %d expected (%s, %s)" (List.length found) (List.length expected) (if backwards then "backwards" else "forwards") (if once then "once" else "all"))
      done)

let%test_unit "sorting" =
  Random.init 4;
  with_table (fun txn table ->
      for round = 1 to 150 do
        L.clear txn table;
        let n = if round mod 50 = 0 then 9000 else Random.int 60 in
        let docs = List.init n (fun _ -> Random_bson.document 2) in
        List.iteri (fun n d -> L.put txn table (key n) (Codec.encode d)) docs;
        let raws = all txn table () in
        let docs = List.map (fun raw -> (Raw.key raw, Raw.decode raw)) raws in
        for _ = 1 to if n > 1000 then 3 else 20 do
          let fields = List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (1 + Random.int 2) (fun _ -> (Random_bson.path (), Bson.Int (Random_bson.pick [ 1; -1 ])))) in
          match Query.Sorter.compile (Bson.Document (List.filter (fun (name, _) -> name <> "") fields)) with
          | exception Query.Refused.Refused _ -> ()
          | order ->
            let skip = Random_bson.pick [ 0; 0; 3 ] and limit = Random_bson.pick [ max_int; 1; 7; 500; 5000 ] in
            let expected = List.map fst (List.stable_sort (fun (_, a) (_, b) -> Query.Sorter.compare order a b) docs) in
            let expected = List.of_seq (Seq.take limit (Seq.drop skip (List.to_seq expected))) in
            let scan = Scan.open_ txn ~records:table ~once:false ~at_once:64 [ everything table ] and sort = Sort.create ~skip ~limit in
            let turned (v, down) = let e = Query.Key_codec.encode v in if down then Query.Key_codec.complement e else e in
            let by raw = String.concat "" (List.map turned (Query.Sorter.keys order (Raw.decode raw))) in
            while not (Scan.at_end scan) do List.iter (fun raw -> Sort.add sort raw ~key:(by raw)) (Sort.take sort scan None order) done;
            let rec go found = if Sort.at_end sort then List.concat (List.rev found) else go (Sort.next sort ~most:max_int :: found) in
            let found = List.map Raw.key (go []) in
            Scan.close scan;
            Sort.close sort;
            if found <> expected then fail (Printf.sprintf "%d documents by %s, skip %d limit %d" n (show (Bson.Document fields)) skip limit)
        done
      done)

let () = exit (run ())
