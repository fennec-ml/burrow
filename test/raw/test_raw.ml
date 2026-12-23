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

let () = exit (run ())
