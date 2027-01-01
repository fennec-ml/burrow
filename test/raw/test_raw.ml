(* What the C in lib/raw says is what the OCaml in lib/core says: of any document, and any selector. *)
open Support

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
          let wanted = [ "a"; "k"; "eighty88"; "a name that is longer than eight" ] in
          let part = Raw.decode ~only:wanted raw in
          same "in part" ~expected:(Codec.decode_fields wanted bytes) ~got:part;
          List.iter (fun name -> check "the first with each name" (Option.equal Bson.same (Bson.get expected name) (Bson.get part name))) wanted;
          let by_names many = let names = List.init many (Printf.sprintf "none %d") @ wanted in same "by many names" ~expected:(Codec.decode_fields names bytes) ~got:(Raw.decode ~only:names raw) in
          List.iter by_names [ 2; 40; 100 ])
        (List.combine docs found))

let%test_unit "names and texts of every length are decoded alike" =
  let around n = List.init 24 (fun k -> n - 12 + k) in
  with_table (fun txn table ->
      let expected =
        List.concat_map
          (fun name ->
            List.map
              (fun text -> d [ ("a", Bson.Int 1); (String.make name 'n', String (String.make text 't')); ("list", Array [ String (String.make text 'u'); Null ]); ("z", Bool true) ])
              ((0 :: 9 :: around 1568) @ around 1650))
          ((1 :: 9 :: around 392) @ around 430)
      in
      List.iteri (fun n doc -> L.put txn table (key n) (Codec.encode doc)) expected;
      let got = List.map Raw.decode (all txn table ()) in
      Gc.compact ();
      List.iter2 (fun expected got -> same "whole" ~expected ~got) expected got)

(* each round asks some questions about some documents; one of so many can be left to OCaml *)
let agree ?(vouched = []) ?collation ~rounds ~documents ~selectors ~of_ () =
  let unsure = ref 0 and asked = ref 0 in
  let ask txn table docs selector =
    match Query.Matcher.compile ~vars:(vars collation) selector with
    | exception Query.Refused.Refused _ -> ()
    | m ->
      let found = Hashtbl.create 50 in
      List.iter (fun (r : Raw.t) -> Hashtbl.replace found (Raw.key r) r.sure) (all txn table ~test:(Query.Matcher.test (Query.Matcher.vouched vouched m)) ());
      List.iteri
        (fun n doc ->
          incr asked;
          let expected = Query.Matcher.matches m doc in
          match Hashtbl.find_opt found (key n) with
          | Some false -> incr unsure
          | verdict -> if expected <> (verdict = Some true) then fail (Printf.sprintf "%s of %s is %b" (show selector) (show doc) expected))
        docs
  in
  with_table (fun txn table ->
      for _ = 1 to rounds do
        L.clear txn table;
        List.iteri (fun n d -> L.put txn table (key n) (Codec.encode d)) (documents ());
        List.iter (ask txn table (List.map Raw.decode (all txn table ()))) (selectors ())
      done);
  check (Printf.sprintf "%d of %d left to OCaml" !unsure !asked) (!unsure * of_ < !asked)

let fifty document () = List.init 50 (fun _ -> document ())
let hundred selector () = List.init 100 (fun _ -> selector ())
let random_documents = fifty (fun () -> Random_bson.document 3)
let random_selectors = hundred (fun () -> Random_bson.selector 2)

let%test_unit "selectors say the same [budget 10s: it asks a million times]" =
  Random.init 2;
  agree ~rounds:200 ~documents:random_documents ~selectors:random_selectors ~of_:10 ()

let%test_unit "so do selectors with a collation" =
  Random.init 7;
  let ask of_ collation = agree ?collation ~rounds:20 ~documents:random_documents ~selectors:random_selectors ~of_ () in
  List.iter (ask 10) collations;
  ask 2 for_ocaml

(* Some weights that are the same are written as how many they are, with 33 or 97 to a byte. *)
let texts =
  let rows n = let a = String.make n 'a' and b = String.make n 'B' in [ a; b; a ^ "B"; b ^ "a"; "B" ^ a; "a" ^ b ] in
  List.init 128 (fun c -> String.make 1 (Char.chr c))
  @ List.concat_map rows [ 2; 33; 34; 66; 67; 97; 98; 194; 195; 500; 501 ]
  @ [ ""; "ab"; "c\u{30c}"; "c\u{30c}b"; "ch"; "Ch"; "hc"; "a\u{301}"; "\u{e1}"; "a\000b"; "a b"; "ab-"; "\xff"; "a\xff" ]

let each_against_each values of_ collation =
  let selectors () = List.concat_map (fun v -> List.map (fun op -> d [ ("t", d [ (op, v) ]) ]) [ "$eq"; "$lt"; "$gte" ]) values in
  agree ?collation ~rounds:1 ~documents:(fun () -> List.map (fun v -> d [ ("t", v) ]) values) ~selectors ~of_ ()

let%test_unit "every text against every other one" =
  let ask = each_against_each (List.map Bson.str texts) in
  List.iter (ask 10) collations;
  ask 0 for_ocaml

let%test_unit "and those that are deep in a value" =
  let with_ text = [ text; d [ ("x", text) ]; Bson.array [ text ]; Bson.array [ d [ ("x", text) ] ] ] in
  let values = List.concat_map with_ (List.map Bson.str [ ""; "a"; "A"; "b"; "aB"; "ab"; "c\u{30c}" ]) in
  List.iter (each_against_each values 0) collations

(* What is longer than a word is compared from its end, and that can go well nearly to its beginning wherever it is tried. *)
let%test_unit "a text in a long one" =
  let a n = String.make n 'a' in
  let ask ?(options = "") wanted text =
    with_table (fun txn table ->
        L.put txn table (key 0) (Codec.encode (d [ ("t", Bson.str text) ]));
        let m = Query.Matcher.compile (d [ ("t", Bson.Regex { pattern = wanted; options }) ]) in
        match all txn table ~test:(Query.Matcher.test m) () with [] -> "no" | [ { sure = true; _ } ] -> "yes" | _ -> "left to OCaml")
  in
  let is expected ?options wanted text = check_eq (Printf.sprintf "%d in %d" (String.length wanted) (String.length text)) ~expected ~got:(ask ?options wanted text) in
  is "yes" (a 3000 ^ "b") (a 100_000 ^ "b");
  is "yes" ~options:"i" (a 3000 ^ "B") (a 100_000 ^ "b");
  is "no" (a 3000 ^ "b") (a 100_000);
  is "no" ("ab" ^ a 200) (a 201);
  is "left to OCaml" ("ab" ^ a 200) (a 100_000);
  is "left to OCaml" ("ab" ^ a 3000) (a 100_000)

(* OCaml lets others go on while it looks at such a document, and C does not. *)
let%test_unit "very many conditions for very many values" =
  let n = 5000 and long = Bson.str (String.make 100_000 'a') in
  let numbered f = List.init n (fun k -> f (string_of_int k) (Bson.int k)) in
  let doc =
    d ([ ("l", Bson.array (numbered (fun _ k -> k))); ("deep", Bson.array (numbered (fun _ k -> d [ ("a", k) ]))); ("t", long) ]
       @ numbered (fun name k -> ("f" ^ name, k)) @ [ ("last", Bson.int 1) ])
  in
  let is_not op v = d [ (op, v) ] in
  let pattern k = Bson.Regex { pattern = Printf.sprintf "b%d" k; options = "" } in
  let conditions : (string * (int -> string * Bson.t)) list =
    [ ("elements", fun k -> ("l", Bson.int (-1 - k))); ("documents", fun k -> ("deep.a", Bson.int (-1 - k)));
      ("elements that match", fun k -> ("deep", is_not "$elemMatch" (d [ ("a", Bson.int (-1 - k)) ]))); ("how many", fun k -> ("l", is_not "$size" (Bson.int (n + 1 + k))));
      ("behind others", fun k -> ("last", Bson.int (-1 - k))); ("patterns", fun k -> ("t", pattern k));
      ("a list of patterns", fun k -> ("t", is_not "$in" (Bson.array [ pattern k; pattern (-k) ]))) ]
  in
  with_table (fun txn table ->
      List.iter (fun k -> L.put txn table (key k) (Codec.encode doc)) (List.init 40 Fun.id);
      let count selector =
        let test = Some Query.Matcher.(test (compile selector)) in
        let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ records table [ everything ] ] in
        let rec go calls sure doubts =
          if Scan.at_end scan then (calls, sure, doubts)
          else let s, l = Scan.count scan test in go (calls + 1) (sure + s) (doubts + List.length l)
        in
        Fun.protect (fun () -> go 0 0 0) ~finally:(fun () -> Scan.close scan)
      in
      let none_of some condition = d [ ("$nor", Bson.array (List.init some (fun k -> d [ condition k ]))) ] in
      let ask (what, condition) =
        let calls, sure, doubts = count (none_of 5 condition) in
        check_eq what ~show:string_of_int ~expected:40 ~got:(sure + doubts);
        check (what ^ ": one call after the other") (doubts < 4 && calls > 1);
        let _, sure, doubts = count (none_of 1000 condition) in
        check (what ^ ": left to OCaml") (sure = 0 && doubts = 40)
      in
      List.iter ask conditions)

let%test_unit "so do places" =
  Random.init 5;
  let towns = Random_places.towns 3 in
  let at () = Random_places.somewhere towns in
  let asked ?(field = "p") on_what () = Bson.doc [ (field, on_what (at ())) ] in
  let place ~points () = Bson.doc [ ("n", Random_bson.document 2); ("p", Random_places.place ~points (at ())) ] in
  let several () = Bson.doc [ ("p", Bson.array (Random_places.some 3 (place ~points:true))) ] in
  let agree rounds document selector of_ = agree ~rounds ~documents:(fifty document) ~selectors:(hundred selector) ~of_ () in
  agree 20 (place ~points:true) (asked Random_places.on_earth) 20;
  agree 20 (place ~points:true) (asked Random_places.on_map_only) 20;
  agree 10 (place ~points:false) (asked Random_places.on_earth) 3;
  agree 10 several (asked ~field:"p.p" Random_places.on_earth) 20

(* the pairs of a shape *)
let rec corners : Bson.t -> (float * float) list = function
  | Array [ Float x; Float y ] -> [ (x, y) ]
  | Array l -> List.concat_map corners l
  | Document l -> List.concat_map (fun (_, v) -> corners v) l
  | _ -> []

let%test_unit "and which shapes have a point, that an index has vouched for" =
  Random.init 6;
  let open Random_places in
  let towns = towns 3 and there = ref [] in
  let rec document () =
    let shape = with_inside (somewhere towns) (any_size (-4.) 1.) in
    if Query.Geo.places shape = [] then document () else (there := List.filteri (fun k _ -> k < 1000) (corners shape @ !there); d [ ("p", shape) ])
  in
  (* close to a corner, as far east or as far north, or anywhere there *)
  let point () =
    let x, y = one_of !there in
    let east, north = match Random.int 4 with 0 -> (0., 1.) | 1 -> (1., 0.) | _ -> (1., 1.) and far = any_size (-7.) 0.5 in
    on_map (x +. (east *. between (-.far) far), y +. (north *. between (-.far) far))
  in
  let selector () = d [ ("p", of_ "$geoIntersects" "$geometry" (geojson "Point" (pair (point ())))) ] in
  agree ~vouched:[ "p" ] ~rounds:40 ~documents:(fifty document) ~selectors:(hundred selector) ~of_:5 ()

(* ranges of keys that are asked in any way, against a list *)
let%test_unit "scans" =
  Random.init 3;
  with_table (fun txn table ->
      let keys = List.init 700 key in
      let there = Hashtbl.of_seq (Seq.map (fun k -> (k, ())) (List.to_seq keys)) in
      List.iter (fun k -> L.put txn table k (Codec.encode (Bson.doc [ ("k", Bson.str k) ]))) keys;
      (* an entry is a letter, a number, and the key of a document *)
      let id e = String.sub e 3 6 in
      let index name ids =
        let table = Option.get (L.dbi_open txn name ~create:true) in
        let entries = List.sort_uniq compare (List.init 900 (fun _ -> Printf.sprintf "%c%02d%s" (Random_bson.pick [ 'a'; 'b'; 'c' ]) (Random.int 30) (key (Random.int ids)))) in
        put_entries txn table (List.map (fun e -> (String.sub e 0 3, id e)) entries);
        (table, entries)
      in
      let good = index "good" 700 and with_some_gone = index "bad" 750 in
      let without_first_letter e = String.sub e 1 (String.length e - 1) in
      for _ = 1 to 3000 do
        let backwards = Random.bool () in
        let index, entries = if Random.bool () then good else with_some_gone in
        let turned l = if backwards then List.rev l else l in
        let run letter : Scan.run =
          let bound () = Printf.sprintf "%c%02d" letter (Random.int 32) in
          let points = List.sort_uniq compare (List.init (2 * (1 + Random.int 3)) (fun _ -> bound ())) in
          let rec ranges : string list -> Scan.range list = function lo :: hi :: rest -> { lo; hi = Some hi } :: ranges rest | _ -> [] in
          let whole : Scan.range = { lo = String.make 1 letter; hi = Some (String.make 1 (Char.chr (Char.code letter + 1))) } in
          { table = index; index = true; prefix = 1; ranges = nowhere_inside (turned (if Random.int 3 = 0 then [ whole ] else ranges points)); values = []; inside = []; turns = [] }
        in
        let letters = List.filter (fun _ -> Random.int 3 > 0) [ 'a'; 'b'; 'c' ] in
        let part : Scan.part = { backwards; runs = List.map run letters; certain = false; key = None } in
        (* records by their keys, of which some are gone *)
        let wanted = turned (List.sort_uniq compare (List.init (Random.int 90) (fun _ -> key (Random.int 800)))) in
        let single = records table ~backwards (List.map (fun k : Scan.range -> { lo = k; hi = Some (k ^ "\000") }) wanted) in
        let parts = part :: (match Random.int 6 with 0 -> [ records table ~backwards [ everything ] ] | 1 | 2 -> [ single ] | _ -> []) in
        let inside (r : Scan.range) e = e >= r.lo && match r.hi with None -> true | Some hi -> e < hi in
        let ids_of (p : Scan.part) =
          if p == single then List.filter (Hashtbl.mem there) wanted
          else if p != part then turned keys
          else
            List.concat_map (fun (r : Scan.run) -> List.concat_map (fun (range, _) -> List.filter (inside range) entries) r.ranges) p.runs
            |> List.sort (fun a b -> compare (without_first_letter a, a) (without_first_letter b, b))
            |> turned |> List.map id
            |> List.filter (Hashtbl.mem there)
        in
        let expected = List.concat_map ids_of parts and once = Random_bson.pick (if parts = [ part ] then [ Scan.Never; If_several; Always ] else [ Never; Always ]) in
        let seen = Hashtbl.create 1000 in
        let expected = if once <> Never then List.filter (fun id -> (not (Hashtbl.mem seen id)) && (Hashtbl.add seen id (); true)) expected else expected in
        (* what is passed over is not looked up, so it would count even if it is gone *)
        let skip = if index == fst good && not (List.memq single parts) then Random_bson.pick [ 0; 1; 40; 500 ] else 0 in
        let scan = Scan.open_ txn ~records:table (how once) ~at_once:(1 + Random.int 70) parts in
        let rec pass n = if n > 0 && not (Scan.at_end scan) then pass (n - Scan.skip scan ~most:n) in
        let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan None ~most:(1 + Random.int 100) :: found) in
        pass skip;
        let found = List.map Raw.key (go []) in
        Scan.close scan;
        if found <> List.of_seq (Seq.drop skip (List.to_seq expected)) then
          fail (Printf.sprintf "%d found, %d expected (%s, %s)" (List.length found) (List.length expected) (if backwards then "backwards" else "forwards") (if once = Never then "all" else "once"))
      done)

(* Who looks for a few of which hardly any count has many looked up at once. What was not needed is there for the next call, whatever that wants to know. *)
let%test_unit "a few at a time, in steps of any length" =
  Random.init 10;
  let n = 3000 and asked = ref 0 and kept = ref 0 in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "entries" ~create:true) in
      let docs = Array.init n (fun k -> d [ ("n", Bson.int (k * 7919 mod 100)) ]) in
      Array.iteri (fun k doc -> L.put txn table (key k) (Codec.encode doc)) docs;
      let place k = k * 31 mod n in
      put_entries txn index (List.init n (fun k -> (key (place k), key k)));
      let below most = d [ ("n", d [ ("$lt", Bson.int most) ]) ] in
      let only_ocaml most = d [ ("$expr", d [ ("$gt", Bson.array [ Bson.int most; Bson.str "$n" ]) ]) ] in
      for _ = 1 to 400 do
        let most = Random_bson.pick [ 0; 1; 3; 30; 100 ] and backwards = Random.bool () in
        let selector = Random_bson.pick [ None; Some (below most); Some (d [ ("$or", Bson.array [ below (most / 2); only_ocaml most ]) ]) ] in
        let matcher = Option.map Query.Matcher.compile selector in
        let counts doc = Option.fold matcher ~none:true ~some:(fun m -> Query.Matcher.matches m doc) and test = Option.map Raw.test matcher in
        let matches (raw : Raw.t) = raw.sure || counts (Raw.decode raw) in
        let through_index = Random.bool () in
        let run : Scan.run = { table = (if through_index then index else table); index = through_index; prefix = 0; ranges = nowhere_inside [ everything ]; values = []; inside = []; turns = [] } in
        let scan = Scan.open_ txn ~records:table (how Never) ~at_once:(1 + Random.int 256) [ { backwards; runs = [ run ]; certain = false; key = None } ] in
        let all = List.init n Fun.id in
        let all = if through_index then List.sort (fun a b -> compare (place a) (place b)) all else all in
        let left = ref (List.filter (fun k -> counts docs.(k)) (if backwards then List.rev all else all)) in
        let leave k = left := List.filteri (fun i _ -> i >= k) !left in
        let few = !asked + 40 in
        while not (Scan.at_end scan) do
          let before = Scan.documents scan and most = if !asked < few then Random_bson.pick [ 1; 1; 2; 5; 25 ] else 300 in
          (match Random.int 5 with
           | 0 when selector = None -> leave (Scan.skip scan ~most:(Random.int 50))
           | 1 -> let sure, others = Scan.count scan test in leave (sure + List.length (List.filter matches others))
           | _ ->
             let steps = Random_bson.pick [ None; None; Some 1; Some 40 ] in
             let found = List.filter matches (Scan.next ?steps scan test ~most) in
             check "the next ones" (List.map Raw.key found = List.map key (List.filteri (fun i _ -> i < List.length found) !left));
             if found <> [] && Scan.documents scan = before then incr kept;
             leave (List.length found));
          incr asked
        done;
        check "none is missing" (!left = []);
        check (Printf.sprintf "%d of %d were looked at" (Scan.documents scan) n) (Scan.documents scan <= n);
        Scan.close scan
      done);
  check (Printf.sprintf "%d of %d found something without a look" !kept !asked) (!kept > 40)

(* From one to the next it goes only so far up the tree as it has to: in small tables and in those of several levels, with ranges side by side and far apart, long
   and short, and also with some that are not in the order of the scan. *)
let%test_unit "ranges one after the other" =
  Random.init 17;
  (* [keys] are all that is in the table, in their order, and [ids] what they lead to; a bound is somewhere near one of them *)
  let ask scan_of ~keys ~ids bound =
    let n = Array.length keys and sometimes () = Random.int 20 = 0 in
    let bound at = bound keys.(Int.max 0 (Int.min at (n - 1))) in
    let place bound =
      let rec go lo hi = if lo = hi then lo else let k = (lo + hi) / 2 in if keys.(k) < bound then go (k + 1) hi else go lo k in
      go 0 n
    in
    let backwards = Random.bool () and step = Random_bson.pick [ 1; 10; 300; n ] in
    let rec some at many : Scan.range list =
      if many = 0 then []
      else
        let lo = at + Random.int step in
        let hi = lo + Random.int (Random_bson.pick [ 2; 3; 100; 1 + step ]) - if sometimes () then Random.int step else 0 in
        { lo = (if sometimes () then "" else bound lo); hi = (if sometimes () then None else Some (bound hi)) } :: some (if sometimes () then 0 else hi) (many - 1)
    in
    let ranges = some 0 (1 + Random.int 12) in
    let ranges = if backwards then List.rev ranges else ranges in
    let of_range (r : Scan.range) =
      let first = place r.lo and behind = match r.hi with None -> n | Some hi -> place hi in
      Array.init (Int.max 0 (behind - first)) (fun k -> ids.(if backwards then behind - 1 - k else first + k))
    in
    let expected = Array.concat (List.map of_range ranges) in
    let scan = scan_of ~backwards ranges in
    let wrong what =
      let show (r : Scan.range) = Printf.sprintf "%S-%S" r.lo (Option.value ~default:"" r.hi) in
      fail (Printf.sprintf "%s of %d, %s: %s" what n (if backwards then "backwards" else "forwards") (String.concat " " (List.map show ranges)))
    in
    let rec go at =
      if Scan.at_end scan then at
      else
        match Random.int 20 with
        | 0 -> go (at + fst (Scan.count scan None))
        | k when k < 10 -> go (at + Scan.skip scan ~most:(1 + Random.int (Random_bson.pick [ 1; 40; n ])))
        | _ ->
          let found = Scan.next scan None ~most:(1 + Random.int (Random_bson.pick [ 1; 40; 200 ])) in
          let is_right i raw = at + i < Array.length expected && Raw.key raw = expected.(at + i) in
          List.iteri (fun i raw -> if not (is_right i raw) then wrong (Printf.sprintf "%S behind %d others" (Raw.key raw) (at + i))) found;
          go (at + List.length found)
    in
    let got = go 0 in
    Scan.close scan;
    if got <> Array.length expected then wrong (Printf.sprintf "%d and not %d" got (Array.length expected))
  in
  let most = 9000 in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "entries" ~create:true) and few = Option.get (L.dbi_open txn "few" ~create:true) in
      let nothing = Codec.encode (d []) in
      for k = 0 to most - 1 do L.put txn table (key k) nothing done;
      let scan_of ~index table ~records ~backwards ranges =
        let run : Scan.run = { table; index; prefix = 0; ranges = nowhere_inside ranges; values = []; inside = []; turns = [] } in
        Scan.open_ txn ~records (how Never) ~at_once:256 [ { backwards; runs = [ run ]; certain = true; key = None } ]
      in
      (* entries of numbers with texts behind them *)
      List.iter
        (fun (n, filler) ->
          L.clear txn index;
          let ids = Array.init n key in
          let values = Array.init n (fun k -> key (3 * k) ^ String.make (Random.int (filler + 1)) 'x') in
          put_entries txn index (List.init n (fun k -> (values.(k), ids.(k))));
          let bound k = key (int_of_string (String.sub k 0 6) + Random.int 3) in
          for _ = 1 to 400 do ask (scan_of ~index:true index ~records:table) ~keys:(Array.map2 ( ^ ) values ids) ~ids bound done)
        [ (1, 10); (40, 10); (3000, 10); (most, 300) ];
      (* documents by keys of few different bytes, which begin and end alike in all ways *)
      List.iter
        (fun (n, longest) ->
          L.clear txn few;
          let byte () = Random_bson.pick [ '\000'; '\001'; 'a' ] in
          let some_key _ = String.init (1 + Random.int longest) (fun k -> if k = 0 then 'a' else byte ()) in
          let keys = Array.of_list (List.sort_uniq compare (List.init n some_key)) in
          Array.iter (fun key -> L.put txn few key nothing) keys;
          let bound k = match Random.int 4 with 0 -> k | 1 -> k ^ "\000" | 2 -> String.sub k 0 (1 + Random.int (String.length k)) | _ -> k ^ String.make 1 (byte ()) in
          for _ = 1 to 400 do ask (scan_of ~index:false few ~records:few) ~keys ~ids:keys bound done)
        [ (3, 3); (400, 9); (4000, 20); (4000, 60) ])

(* What a scan has is its own as long as it is open, whatever is opened and closed meanwhile, here or in other domains. *)
let%test_unit "several scans at a time" =
  let in_turns seed =
    let random = Random.State.make [| seed |] in
    let some n = Random.State.int random n and n = 300 and before = Raw.held () in
    with_table (fun txn table ->
        for k = 0 to n - 1 do L.put txn table (key k) (Codec.encode (d [ ("k", Bson.int k) ])) done;
        (* very many single ones need more room than is usual *)
        let begin_ () =
          let single = List.sort compare (List.init (some 5000) (fun _ -> key (some n))) and from = some n in
          let wanted, ranges =
            if some 3 = 0 then (single, List.map (fun k -> { Scan.lo = k; hi = Some (k ^ "\000") }) single)
            else (List.init (n - from) (fun k -> key (from + k)), [ { Scan.lo = key from; hi = None } ])
          in
          (Scan.open_ txn ~records:table (how Never) ~at_once:(1 + some 64) [ records table ranges ], ref wanted)
        in
        let rec go turns those =
          let which = some (Int.max 1 (List.length those)) in
          let others = List.filteri (fun i _ -> i <> which) those in
          match List.nth_opt those which with
          | None when turns = 0 -> ()
          | Some (scan, _) when turns = 0 || some 6 = 0 -> Scan.close scan; go (Int.max 0 (turns - 1)) others
          | Some (scan, left) when List.compare_length_with those 6 > 0 || some 3 > 0 ->
            let found = List.map Raw.key (Scan.next scan None ~most:(1 + some 100)) in
            check "its own" (found = List.filteri (fun i _ -> i < List.length found) !left);
            left := List.filteri (fun i _ -> i >= List.length found) !left;
            check "all of them" (!left = [] || not (Scan.at_end scan));
            go (turns - 1) those
          | _ -> go (turns - 1) (begin_ () :: those)
        in
        go 1000 [];
        let kept = Raw.held () in
        check "one of them is kept, and no large one" (kept - before < 70_000);
        let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ records table [ everything ] ] in
        check "for the next one" (Raw.held () = kept);
        Scan.close scan)
  in
  in_turns 0;
  List.iter Domain.join (List.init 3 (fun seed -> Domain.spawn (fun () -> in_turns (seed + 1))))

(* Each thread keeps some room for its next scan, until it ends. *)
let%test_unit "a thread that is over leaves nothing" =
  if Sys.getenv_opt "ASAN_OPTIONS" <> None then Hunt_unit.skip "test/sanitized.sh keeps something of each thread itself";
  let resident () =
    let ps = Unix.open_process_in (Printf.sprintf "ps -o rss= -p %d" (Unix.getpid ())) in
    let kilobytes = String.trim (In_channel.input_all ps) in
    ignore (Unix.close_process_in ps);
    int_of_string_opt kilobytes
  in
  with_table (fun txn table ->
      L.put txn table (key 1) (Codec.encode (d []));
      let some_threads n = for _ = 1 to n do Domain.join (Domain.spawn (fun () -> check "one" (List.length (all txn table ()) = 1))) done in
      some_threads 100;
      let before = resident () in
      some_threads 1000;
      match (before, resident ()) with
      | Some before, Some now -> check (Printf.sprintf "%d kB before, %d now" before now) (now - before < 4_000)
      | _ -> ())

(* entries of several values, some of them turned around, of which some have to be in ranges, and sometimes the id as well *)
let%test_unit "values in keys" =
  Random.init 6;
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "entries" ~create:true) in
      let ids = List.init 400 key in
      let is_there id = int_of_string id mod 7 <> 0 in
      List.iter (fun id -> if is_there id then L.put txn table id (Codec.encode (Bson.doc [ ("k", Bson.str id) ]))) ids;
      for _ = 1 to 150 do
        L.clear txn index;
        let turned = List.init (1 + Random.int 3) (fun _ -> Random.bool ()) in
        let values = List.init (1 + Random.int 12) (fun _ -> Random_bson.value 2) in
        let encode turned v = let e = Query.Key_codec.encode v in if turned then Query.Key_codec.complement e else e in
        let entries =
          List.init (Random.int 1500) (fun _ -> (List.map (fun down -> encode down (Random_bson.pick values)) turned, Random_bson.pick ids))
          |> List.filter (fun (values, _) -> List.fold_left (fun n v -> n + String.length v) 0 values < 1900)
          |> List.sort_uniq (fun (a, x) (b, y) -> compare (String.concat "" a ^ x) (String.concat "" b ^ y))
        in
        put_entries txn index (List.map (fun (values, id) -> (String.concat "" values, id)) entries);
        for _ = 1 to 40 do
          let asked turned any : Scan.value =
            let rec ranges : string list -> Scan.range list = function
              | [ lo; _ ] when Random.int 4 = 0 -> [ { lo; hi = None } ]
              | lo :: hi :: rest -> { lo; hi = Some hi } :: ranges rest
              | _ -> []
            in
            { turned; within = ranges (List.sort_uniq compare (List.init (2 * Random.int 4) (fun _ -> any ()))); place = None }
          in
          let of_value turned = asked turned (fun () -> encode turned (Random_bson.pick (Random_bson.value 1 :: values))) in
          let of_all () = List.map of_value turned @ if Random.bool () then [ asked false (fun () -> Random_bson.pick ids) ] else [] in
          let is_in e (r : Scan.range) = r.lo <= e && match r.hi with None -> true | Some hi -> e < hi in
          let rec fits (asked : Scan.value list) parts =
            match (asked, parts) with { within; _ } :: asked, e :: parts -> (within = [] || List.exists (is_in e) within) && fits asked parts | _ -> true
          in
          let less = if Random.int 3 = 0 then [] else of_all () in
          let asked = of_all () and backwards = Random.bool () and once = Random_bson.pick [ Scan.Never; Never; If_several; Always ] in
          let each = if once <> Never || Random.bool () then 0 else 1 + Random.int (List.length turned) in
          (* all entries in one range or in several, and of those that are inside something else is asked, or nothing *)
          let cuts = if entries = [] || each > 0 then [] else List.sort_uniq compare (List.init (Random.int 6) (fun _ -> let values, id = Random_bson.pick entries in String.concat "" values ^ id)) in
          let ends = List.map Option.some cuts @ [ None ] in
          let ranges = List.map2 (fun lo hi : (Scan.range * bool) -> ({ lo; hi }, Random.bool ())) ("" :: cuts) ends in
          let is_inside = match ranges with [ (_, inside) ] -> Fun.const inside | _ -> fun key -> snd (List.find (fun (range, _) -> is_in key range) ranges) in
          let is_good (values, id) =
            fits (if is_inside (String.concat "" values ^ id) then less else asked) (values @ [ id ])
          in
          let opened ~whole =
            let ranges = if backwards then List.rev ranges else ranges in
            let part : Scan.part = { backwards; runs = [ { table = index; index = true; prefix = 0; ranges; values = asked; inside = less; turns = [] } ]; certain = true; key = None } in
            Scan.open_ txn ~records:table { once; each; nulls = 0; whole } ~at_once:(1 + Random.int 70) [ part ]
          in
          let found ~whole =
            let scan = opened ~whole in
            let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (Scan.next scan None ~most:(1 + Random.int 100) :: found) in
            let found = List.map Raw.key (go []) in
            Scan.close scan;
            found
          in
          let all_fit = List.filter (fun (values, id) -> fits asked (values @ [ id ])) entries in
          let tried = trial txn index ~backwards ~steps:max_int everything asked in
          let near what expected got =
            (* how many there are between two of them is a guess, unless they are close to one another *)
            let all_short = List.for_all (fun (values, _) -> String.length (String.concat "" values) < 50) entries in
            let most = if expected = 0 || List.length entries < 20 then 0 else if all_short then List.length entries / 3 else max_int in
            if abs (got - expected) > most then fail (Printf.sprintf "a trial to the end: %d %s, not %d, of %d" got what expected (List.length entries))
          in
          near "in all" (List.length entries) tried.all;
          near "fit" (List.length all_fit) tried.fit;
          let good = List.filter is_good entries in
          if each = 0 && once = Never then begin
            let scan = opened ~whole:max_int in
            let rec counted n = if Scan.at_end scan then n else match Scan.count scan None with sure, [] -> counted (n + sure) | _ -> fail "it is sure of all" in
            check_eq "how many" ~show:string_of_int ~expected:(List.length good) ~got:(counted 0);
            Scan.close scan
          end;
          let good = List.filter (fun (_, id) -> is_there id) good in
          let good = if backwards then List.rev good else good in
          let first by l = List.rev (List.fold_left (fun l x -> if List.exists (fun y -> by x = by y) l then l else x :: l) [] l) in
          let start (values, _) = List.filteri (fun i _ -> i < each) values in
          let ids = List.map snd (if each > 0 then first start good else good) in
          let expected = if once = Never then ids else first Fun.id ids and got = found ~whole:max_int in
          let wrong what = fail (Printf.sprintf "%s: %d found, %d expected of %d (%s, each %d)" what (List.length got) (List.length expected) (List.length entries) (if backwards then "backwards" else "forwards") each) in
          if got <> expected then wrong "all";
          (* a long key counts as one that may fit, unless what is known of it says no *)
          if each = 0 && once = Never then begin
            let rec among found = function [] -> true | id :: rest as ids -> ( match found with [] -> false | f :: found -> among found (if f = id then rest else ids)) in
            if not (among (found ~whole:(Random_bson.pick [ 20; 60 ])) ids) then wrong "with long keys"
          end
        done
      done)

let%test_unit "estimates" =
  Random.init 5;
  let n = 20_000 in
  let in_any_order = List.map snd (List.sort Stdlib.compare (List.init n (fun n -> (Random.bits (), n)))) in
  List.iter
    (fun numbers ->
      with_table (fun txn table ->
          List.iter (fun n -> L.put txn table (key n) (String.make 40 'x')) numbers;
          let estimate from to_ = Scan.estimate txn table { lo = key from; hi = Some (key to_) } (Scan.nowhere ()) in
          let near from to_ =
            let got = estimate from to_ and real = to_ - from in
            check (Printf.sprintf "%d from %d: %d" real from got) (abs (got - real) <= real / 3)
          in
          List.iter (fun (from, to_) -> near from to_) [ (0, 5); (17, 17); (100, 110); (5, 900); (400, 9000); (0, 20_000); (19_000, 20_000); (10_000, 10_010) ];
          for _ = 1 to 200 do let from = Random.int n in near from (from + Random.int (n - from)) done;
          check_eq "the other way round" ~show:string_of_int ~expected:0 ~got:(estimate 900 5);
          check "all" (abs (Scan.estimate txn table everything (Scan.nowhere ()) - n) <= 1)))
    [ List.init n Fun.id; in_any_order ]

let%test_unit "a scan begins where an estimate has been" =
  Random.init 6;
  let way = Scan.nowhere () in
  let within n =
    with_table (fun txn table ->
        List.iter (fun k -> L.put txn table (key (2 * k)) (String.make (Random.int 60) 'x')) (List.init n Fun.id);
        let scan ?from backwards range f =
          let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ records ~backwards table [ range ] ] in
          Option.iter (Scan.go_on scan) from;
          let found = f scan in
          Scan.close scan;
          found
        in
        let read ?from backwards range =
          scan ?from backwards range (fun scan ->
              let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (List.map Raw.key (Scan.next scan None ~most:(1 + Random.int 64)) :: found) in
              go [])
        in
        let tried ?from backwards range = scan ?from backwards range (Scan.try_ ~steps:40) in
        for _ = 1 to 300 do
          let from = Random.int ((2 * n) + 2) in
          let lo = if Random.int 9 = 0 then "" else key from and hi = if Random.int 9 = 0 then None else Some (key (from + Random.int (Random_bson.pick [ 4; 60; 2 * (n + 1) ]))) in
          let range = { Scan.lo; hi } and backwards = Random.bool () in
          let entries = Scan.estimate txn table range way in
          let expected = read backwards range and got = read ~from:way backwards range in
          let what = Printf.sprintf "%d entries, %s to %s, backwards %b" n lo (Option.value hi ~default:"the end") backwards in
          check_eq what ~show:(String.concat " ") ~expected ~got;
          let trial = tried backwards range in
          check (what ^ ", tried") (trial = tried ~from:way backwards range);
          let several = List.length expected in
          if several < 20 then check_eq (what ^ ", estimated") ~show:(fun (a, b) -> Printf.sprintf "%d and %d" a b) ~expected:(several, several) ~got:(entries, trial.all)
        done;
        (* it does not look for it again: from another place it goes on from there *)
        if n > 100 then begin
          ignore (Scan.estimate txn table { lo = key 100; hi = Some (key 110) } way);
          check_eq "from there" ~show:(String.concat " ") ~expected:(List.map key [ 100; 102; 104; 106; 108 ]) ~got:(read ~from:way false { lo = key 90; hi = Some (key 110) })
        end)
  in
  List.iter within [ 0; 1; 7; 200; 5000 ]

let%test_unit "a trial of some steps" =
  Random.init 7;
  let encode v = Query.Key_codec.encode (Bson.int v) in
  with_table (fun txn table ->
      let n = 20_000 in
      (* a hundred values, and behind each of them two hundred others: what [second] makes of these is asked for to be below 100 *)
      let is what ?(from = 0) ?(to_ = 100) second ~expected ~read =
        L.clear txn table;
        for k = 0 to n - 1 do
          let a = k / 200 in
          L.put txn table (encode a ^ encode (second a (k mod 200)) ^ key k) (key k)
        done;
        let whole = { Scan.lo = encode from; hi = Some (encode to_) } in
        let low : Scan.value = { turned = false; within = [ { lo = ""; hi = Some (encode 100) } ]; place = None } and any : Scan.value = { turned = false; within = []; place = None } in
        List.iter
          (fun backwards ->
            let t = trial txn table ~backwards ~steps:128 whole [ any; low ] in
            let within (least, most) got = least <= got && got <= most in
            check (Printf.sprintf "%s, %s: %d read, %d fit of %d" what (if backwards then "backwards" else "forwards") t.read t.fit t.all)
              (within ((to_ - from) * 120, (to_ - from) * 280) t.all && within expected t.fit && within read t.read))
          [ false; true ]
      in
      is "all fit" (fun _ b -> b mod 100) ~expected:(19_000, 21_000) ~read:(19_000, 21_000);
      is "none does" (fun _ b -> 100 + b) ~expected:(0, 900) ~read:(100, 1500);
      is "half of them, side by side" (fun _ b -> b) ~expected:(8_000, 12_000) ~read:(8_000, 13_000);
      is "one in ten, everywhere" (fun a b -> if (a * 7 + b * 13) mod 10 = 0 then 5 else 100 + b) ~expected:(1_000, 4_000) ~read:(1_000, 5_000);
      is "one in two hundred" (fun _ b -> if b = 57 then 50 else 100 + b) ~expected:(50, 600) ~read:(100, 1_500);
      is "those of the last quarter" (fun a b -> if a < 75 then 100 + b else b mod 100) ~expected:(3_000, 11_000) ~read:(3_000, 11_000);
      (* one value in fifty is hardly met, which does not say that there is none *)
      is "all of two values" (fun a b -> if a mod 50 = 7 then b mod 100 else 100 + b) ~expected:(200, 3_000) ~read:(500, 4_000);
      is "a range that is passed as a whole" ~from:96 (fun _ b -> if b < 5 then b else 100 + b) ~expected:(15, 25) ~read:(15, 60);
      is "in a part of the range" ~from:90 (fun a b -> if a < 90 then b mod 100 else 100 + b) ~expected:(0, 50) ~read:(10, 200);
      let nothing = trial txn table ~steps:128 { lo = encode 200; hi = None } [ { turned = false; within = [ everything ]; place = None } ] in
      check "in an empty range" (nothing = { Scan.read = 0; fit = 0; all = 0 }))

let answer f = match f () with ids -> Ok ids | exception Query.Refused.Refused (code, _) -> Error code

let%test_unit "sorting" =
  Random.init 4;
  with_table (fun txn table ->
      for round = 1 to 250 do
        let vars = vars (Random_bson.pick (None :: None :: collations)) in
        L.clear txn table;
        let n = if round mod 50 = 0 then 9000 else Random.int 60 in
        let docs = List.init n (fun _ -> Random_bson.document 2) in
        List.iteri (fun n d -> L.put txn table (key n) (Codec.encode d)) docs;
        let raws = all txn table () in
        let docs = List.map (fun raw -> (Raw.key raw, Raw.decode raw)) raws in
        for _ = 1 to if n > 1000 then 3 else 20 do
          let fields = List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (1 + Random.int 2) (fun _ -> (Random_bson.path (), Bson.Int (Random_bson.pick [ 1; -1 ])))) in
          match Query.Sorter.compile ~vars (Bson.Document (List.filter (fun (name, _) -> name <> "") fields)) with
          | exception Query.Refused.Refused _ -> ()
          | order ->
            let skip = Random_bson.pick [ 0; 0; 3 ] and limit = Random_bson.pick [ max_int; 1; 7; 500; 5000 ] in
            let sorted () = List.map fst (Query.Sorter.sort_by order snd (List.to_seq docs)) in
            let expected = answer (fun () -> List.of_seq (Seq.take limit (Seq.drop skip (List.to_seq (sorted ()))))) in
            let turned (v, down) = let e = Query.Key_codec.encode v in if down then Query.Key_codec.complement e else e in
            let by raw = String.concat "" (List.map turned (Query.Sorter.keys order (Raw.decode raw))) in
            let is_right how take =
              let sort = Sort.create ~wanted:(Query.Num.sum skip limit) in
              let found = answer (fun () -> take sort; List.map Raw.key (those_of sort None ~skip ~limit)) in
              Sort.close sort;
              if found <> expected then fail (Printf.sprintf "%d documents %s by %s, skip %d limit %d" n how (show (Bson.Document fields)) skip limit)
            in
            let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ records table [ everything ] ] in
            is_right "of a scan" (fun sort -> while not (Scan.at_end scan) do List.iter (fun raw -> Sort.add sort raw ~key:(by raw)) (Sort.take sort scan None order) done);
            Scan.close scan;
            is_right "one after the other" (fun sort -> List.iter (fun raw -> if not (Sort.give sort raw order) then Sort.add sort raw ~key:(by raw)) raws)
        done
      done)

(* They go by eight bytes at a time, and whether they are in order already takes a look at all the rest. *)
let%test_unit "sorting by long texts that begin alike, and are nearly in order" =
  let n = 200 and alike = String.make 100_000 'x' in
  with_table (fun txn table ->
      let put k last = L.put txn table (key k) (Codec.encode (d [ ("t", Bson.str (alike ^ key last)) ])) in
      List.iter (fun k -> put k (if k = n - 1 then 0 else k + 1)) (List.init n Fun.id);
      let scan = Scan.open_ txn ~records:table (how Never) ~at_once:64 [ records table [ everything ] ] and sort = Sort.create ~wanted:max_int in
      while not (Scan.at_end scan) do check "none is left to OCaml" (Sort.take sort scan None (Query.Sorter.compile (d [ ("t", Bson.int 1) ])) = []) done;
      let found = List.map Raw.key (those_of sort None ~skip:0 ~limit:max_int) in
      check_eq "in order" ~show:(String.concat " ") ~expected:(List.init n (fun k -> key (if k = 0 then n - 1 else k - 1))) ~got:found;
      Scan.close scan;
      Sort.close sort)

(* Where they are so long that a pile is full before there are twice as many as are wanted, there is another one, and nobody knows yet what comes after the last one
   that is wanted there. *)
let%test_unit "the first ones by long texts" =
  let n = 1000 and wanted = 300 in
  with_table (fun txn table ->
      List.iter (fun k -> L.put txn table (key k) (Codec.encode (d []))) (List.init n Fun.id);
      let sort = Sort.create ~wanted in
      (* the later ones come first, and are the long ones *)
      let add k raw = Sort.add sort raw ~key:(Printf.sprintf "all begin alike, %s%s" (key (n - k)) (if k < 600 then "" else String.make 250_000 ' ')) in
      List.iteri add (all txn table ());
      let found = List.map Raw.key (those_of sort None ~skip:0 ~limit:wanted) in
      check_eq "these" ~show:(String.concat " ") ~expected:(List.init wanted (fun k -> key (n - 1 - k))) ~got:found;
      Sort.close sort)

(* those of the documents that C takes, and how many it takes. What stood beside the keys is [met]. *)
let met = Hashtbl.create 1000
let compare_entries txn table spec docs =
  L.clear txn table;
  let entries = Filling.create () and ids = Random_bson.pick [ Beside.Numbers; Own; Collated ] in
  let encoded = List.mapi (fun n doc -> (key n ^ String.make (Random_bson.pick [ 0; 0; 0; 56; 57; 300; 493; 494 ]) 'x', Codec.encode doc)) docs in
  let taken = List.filter (fun (id, bytes) -> Filling.take_new entries spec ids ~id bytes) encoded in
  Filling.put_down entries txn table;
  let one (id, bytes) =
    let doc = Codec.decode bytes in
    let { Query.Key.keys; _ } = Query.Key.entries spec doc in
    let beside = Beside.of_document spec ids ~id ~several:(List.compare_length_with keys 1 > 0) ~cut:false doc in
    let compare entry =
      match L.get txn table (entry ^ id) with
      | Some found when found = beside && Beside.id ~key:(entry ^ id) found = Some id -> Hashtbl.replace met beside ()
      | found -> fail (Printf.sprintf "%S and not %S beside a key of %s, %s" (Option.value ~default:"nothing" found) beside (show doc) (show spec.keys))
    in
    List.iter compare keys;
    List.length keys
  in
  check_eq "how many entries" ~show:string_of_int ~expected:(List.fold_left (fun n doc -> n + one doc) 0 taken) ~got:(L.entries txn table);
  List.length taken

let%test_unit "entries of an index" =
  Random.init 8;
  let in_c = ref 0 and asked = ref 0 in
  with_table (fun txn table ->
      let of_texts collation =
        let spec = Query.Key.spec ~name:"i" ?collation:(vars collation).collation (d [ ("t", Bson.int 1) ]) in
        let docs = List.map (fun text -> d [ ("t", Bson.str text) ]) texts in
        (* the letters of a collation are known once OCaml has met them *)
        List.iter (fun doc -> ignore (Query.Key.entries spec doc)) docs;
        compare_entries txn table spec docs
      in
      check "of plain texts" (of_texts None >= 190 && List.for_all (fun collation -> of_texts collation >= 180) collations && of_texts for_ocaml = 0);
      let field () = (Random_bson.path (), Bson.int (Random_bson.pick [ 1; -1 ])) in
      let towns = Random_places.towns 3 in
      let place () = Random_bson.pick Random_places.[ point; pair; place ~points:true; place ~points:false ] (Random_places.somewhere towns) in
      let document places =
        let fields = Bson.fields (Random_bson.document 2) and id = ("_id", Random_bson.value 1) in
        let fields = if Random.int 8 = 0 then List.concat_map (fun field -> if Random.int 3 = 0 then [ field; id ] else [ field ]) fields else id :: fields in
        d (if places then Random_bson.pick [ [ ("p", place ()) ] @ fields; fields @ [ ("p", place ()) ] ] else fields)
      in
      for _ = 1 to 2000 do
        let places = Random.int 4 = 0 in
        let { Query.Vars.collation; _ } = vars (Random_bson.pick (None :: None :: collations)) in
        match Query.Key.spec ~name:"i" ~sparse:(Random.bool ()) ?collation (d ((if places then [ ("p", Bson.str "2dsphere") ] else []) @ List.init (1 + Random.int (Random_bson.pick [ 1; 2; 7 ])) (fun _ -> field ()))) with
        | exception Query.Refused.Refused _ -> ()
        | spec ->
          asked := !asked + 8;
          in_c := !in_c + compare_entries txn table spec (List.init 8 (fun _ -> document places))
      done);
  check (Printf.sprintf "C did %d of %d" !in_c !asked) (2 * !in_c > !asked);
  let has what is_one = check what (Seq.exists is_one (Hashtbl.to_seq_keys met)) and first s = Char.code s.[0] in
  let order s = if first s land 64 = 0 then 0 else String.get_uint16_le (s ^ "\000") (if first s land 63 = 63 then 3 else 1) in
  has "one of several" (fun s -> first s > 127);
  has "a long id" (fun s -> first s land 63 = 63);
  has "nothing but the id" (fun s -> String.length s = 1);
  has "seven fields in another order" (fun s -> order s > 720 && order s < 5040)

(* An index can have all that they are sorted by. Then they come as they would without it, and few of them are looked at. *)
let%test_unit "sorting by entries" =
  Random.init 9;
  let entries_taken = ref 0 and spared = ref 0 and left_open = ref 0 and passed_over = ref 0 and ended = ref 0 and full = ref 0 in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "entries" ~create:true) in
      let names = [ "a"; "b"; "c"; "d" ] in
      let rec flat : Bson.t -> Bson.t = function
        | Array l -> ( match l with [] -> Null | x :: _ -> flat x)
        | Document f -> Document (List.map (fun (name, v) -> (name, flat v)) f)
        | v -> v
      in
      for round = 1 to 400 do
        let { Query.Vars.collation; _ } as vars = vars (if Random.bool () then None else Random_bson.pick collations) in
        L.clear txn table;
        L.clear txn index;
        let n = if round mod 40 = 0 then 5000 else Random.int 300 in
        (* few values or many, some of them so long that a key loses its end *)
        let few = List.init 6 (fun _ -> flat (Random_bson.value 2)) and long = Random.int 4 = 0 in
        let value () : Bson.t =
          match Random.int 6 with
          | 0 when long -> Bson.str (String.make (Random_bson.pick [ 1300; 1380; 1390; 2000 ]) 'l' ^ string_of_int (Random.int 9))
          | 0 | 1 -> Bson.int (Random.int 1000)
          | 2 | 3 -> Random_bson.pick few
          | _ -> flat (Random_bson.value 2)
        in
        let document _ = d (List.filter_map (fun name -> if Random.int 8 = 0 then None else Some (name, value ())) names @ [ ("n", Bson.int (Random.int 100)) ]) in
        let fields = List.filteri (fun i _ -> i <= Random.int 4) (List.sort (fun _ _ -> Random.int 3 - 1) names) in
        let spec = Query.Key.spec ~name:"i" ?collation (d (List.map (fun name -> (name, Bson.int (Random_bson.pick [ 1; -1 ]))) fields)) in
        let filling = Filling.create () and whole = 1384 and is_any_cut = ref false in
        let put k doc =
          let id = Query.Key_codec.encode (Bson.int k) in
          let doc = d (("_id", Bson.int k) :: Bson.fields doc) in
          let enter entry =
            let is_cut = String.length entry > whole in
            if is_cut then is_any_cut := true;
            let entry = if is_cut then String.sub entry 0 whole ^ Digest.string entry else entry in
            Filling.add filling ~key:entry ~id ~beside:(Beside.of_document spec Own ~id ~several:false ~cut:is_cut doc)
          in
          match Query.Key.entries spec doc with
          (* a symbol has no collation *)
          | exception Query.Refused.Refused _ -> None
          | { keys; _ } -> L.put txn table id (Codec.encode doc); List.iter enter keys; Some doc
        in
        let docs = List.filter_map Fun.id (List.mapi put (List.init n document)) in
        Filling.put_down filling txn index;
        for _ = 1 to if n > 1000 then 6 else 12 do
          (* by some of its fields, in any order, and perhaps the _id *)
          let by = List.filter (fun _ -> Random.int 3 > 0) (List.sort (fun _ _ -> Random.int 3 - 1) ("_id" :: fields)) in
          let by = if by = [] then [ List.hd fields ] else by in
          let order_spec = d (List.map (fun name -> (name, Bson.int (Random_bson.pick [ 1; -1 ]))) by) in
          let order = Query.Sorter.compile ~vars order_spec in
          let place (name, dir) =
            match List.find_index (fun (f : Query.Key.field) -> f.name = name) spec.fields with
            | Some i -> (i, (List.nth spec.fields i).down <> (dir < 0))
            | None -> (-1, dir < 0)
          in
          let places = List.map place (Query.Sorter.fields order) in
          (* perhaps only the first of them *)
          let is_whole = List.compare_length_with places 1 = 0 || Random.int 3 > 0 in
          let fields = if is_whole then places else List.filteri (fun i _ -> i < List.length places - 1) places in
          let width = List.length spec.fields and backwards = Random.bool () in
          let turned = List.map (fun (f : Query.Key.field) -> f.down) spec.fields and key_of doc = List.hd (Query.Key.entries spec doc).keys in
          (* perhaps only those with the first values of one of them *)
          let values = if docs = [] || Random.bool () then 0 else Random.int width in
          let begins doc = let key = key_of doc in Option.map (String.sub key 0) (List.nth_opt (0 :: Scan.ends key ~turned) values) in
          let at_once, prefix = match if values = 0 then None else begins (Random_bson.pick docs) with Some p when String.length p < 1000 -> (values, p) | _ -> (0, "") in
          let docs = if at_once = 0 then docs else List.filter (fun doc -> begins doc = Some prefix) docs in
          (* so many of them rise in the order of the entries *)
          let rec column i = if i < at_once then column (i + 1) else i in
          let rec rising n next = function
            | (i, _) :: rest when i >= 0 && i < at_once -> rising (n + 1) next rest
            | (i, turned) :: rest when (if i < 0 then width else i) = next && turned = backwards -> rising (n + 1) (next + 1) rest
            | _ -> n
          in
          let leads, before =
            match List.find_opt (fun (i, _) -> i < 0 || i >= at_once) fields with
            | Some (i, _) when Random.int 5 > 0 -> let i = if i < 0 then width else i in (rising 0 i fields, if i = column 0 then 0 else i)
            | _ -> (0, 0)
          in
          let key : Scan.key = { turned; fields; is_whole; leads; before } in
          (* all of them count, or one in some; some of that only OCaml knows *)
          let selector =
            Random_bson.pick
              [ None; Some (d [ ("n", d [ ("$lt", Bson.int (Random_bson.pick [ 0; 3; 30; 90 ])) ]) ]);
                Some (d [ ("$or", Bson.array [ d [ ("n", d [ ("$lt", Bson.int 20) ]) ]; d [ ("$expr", d [ ("$gt", Bson.array [ Bson.str "$n"; Bson.int (Random_bson.pick [ 40; 97 ]) ]) ]) ] ]) ]) ]
          in
          let matcher = Option.map (Query.Matcher.compile ~vars) selector in
          let counts doc = match matcher with None -> true | Some m -> Query.Matcher.matches m doc in
          let test = Option.map (fun m -> Raw.test m) matcher in
          let skip = Random_bson.pick [ 0; 0; 0; 1; 40 ] and limit = Random_bson.pick [ max_int; 1; 1; 7; 25; 200 ] in
          let expected = List.of_seq (Seq.take limit (Seq.drop skip (List.to_seq (Query.Sorter.sort_by order Fun.id (List.to_seq (List.filter counts docs)))))) in
          (* as one range, or as two *)
          let all : Scan.range = if prefix = "" then everything else { lo = prefix; hi = Query.Key_codec.successor prefix } in
          let ranges : Scan.range list =
            match docs with
            | _ :: _ when Random.bool () ->
              let middle = key_of (Random_bson.pick docs) in
              if String.length middle < 1000 && middle > all.lo then [ { all with hi = Some middle }; { all with lo = middle } ] else [ all ]
            | _ -> [ all ]
          in
          let ranges = if backwards then List.rev ranges else ranges in
          let run : Scan.run = { table = index; index = true; prefix = String.length prefix; ranges = nowhere_inside ranges; values = []; inside = []; turns = [] } in
          let part : Scan.part = { backwards; runs = [ run ]; certain = selector = None; key = Some key } in
          let scan = Scan.open_ txn ~records:table { (how Never) with whole } ~at_once:(1 + Random.int 256) [ part ] and sort = Sort.create ~wanted:(Query.Num.sum skip limit) in
          let turned (v, down) = let e = Query.Key_codec.encode v in if down then Query.Key_codec.complement e else e in
          let by_document raw = String.concat "" (List.map turned (Query.Sorter.keys order (Raw.decode raw))) in
          let matches raw = counts (Raw.decode raw) in
          let most = if Random.int 3 = 0 then Some (Random_bson.pick [ 0; 1; 100; 1000 ]) else None in
          (* those that have not said whether they count are asked before the first ones are given, or then *)
          let settles = Random.bool () in
          while (not (Scan.at_end scan)) || (settles && Sort.is_full sort scan) do
            if Scan.at_end scan then incr full;
            let before = Scan.documents scan + Sort.fetched sort in
            List.iter (fun (raw : Raw.t) -> incr left_open; if raw.sure || matches raw then Sort.add sort raw ~key:(by_document raw)) (Sort.take sort scan test order ?most);
            let looked_at = Scan.documents scan + Sort.fetched sort - before in
            (* and once more so many together, as if they came from a disk *)
            Option.iter (fun most -> check (Printf.sprintf "%d looked at, and not %d" looked_at most) (looked_at < Int.max 64 most + 128)) most
          done;
          let others = Option.map (fun _ -> matches) selector in
          let found = List.map Raw.decode (those_of ?others sort test ~skip ~limit) in
          let looked_at = Scan.documents scan + Sort.fetched sort in
          entries_taken := !entries_taken + Sort.taken sort;
          if looked_at < List.length docs then incr spared;
          let read = Array.fold_left ( + ) 0 (Scan.passed scan) in
          if read < List.length docs then incr (if before = 0 then ended else passed_over);
          if leads = 0 && read < List.length docs then fail "not all entries were read";
          if selector = None && is_whole && (not !is_any_cut) && looked_at <> List.length found then
            fail (Printf.sprintf "%d given, but %d and %d looked at of %d: by %s through %s, skip %d limit %d" (List.length found) (Scan.documents scan) (Sort.fetched sort) n (show order_spec) (show spec.keys) skip limit);
          Scan.close scan;
          Sort.close sort;
          let ids = List.map (fun doc -> Option.get (Bson.get doc "_id")) in
          if ids found <> ids expected then
            fail (Printf.sprintf "%d of %d by %s through %s, where %s, skip %d limit %d: %d instead of %d" round n (show order_spec) (show spec.keys)
                    (Option.fold ~none:"all" ~some:show selector) skip limit (List.length found) (List.length expected))
        done
      done);
  check
    (Printf.sprintf "%d entries, %d times not all documents, %d left to OCaml, %d times over some entries, %d times to the end before that, %d times full there" !entries_taken
       !spared !left_open !passed_over !ended !full)
    (!entries_taken > 100_000 && !spared > 1000 && !left_open > 500 && !passed_over > 50 && !ended > 100 && !full > 100)

(* One call does not take all of them. *)
let%test_unit "very many values in a document" =
  let n = 15_000 in
  let numbers f = Bson.array (List.init n (fun k -> f (k * 7919 mod 11_003))) in
  let doc =
    d [ ("one", Bson.int 1); ("l", numbers Bson.int); ("docs", numbers (fun k -> d [ ("a", Bson.int k); ("b", Bson.array [ Bson.int (-k); Bson.str "same" ]) ]));
        ("texts", numbers (fun k -> Bson.str (string_of_int k))); ("few", Bson.array [ Bson.int 1; Bson.array [] ]) ]
  in
  let paths = [ "l"; "docs.a"; "docs.b"; "texts"; "few"; "docs.no"; "one" ] in
  let small = d (List.map (fun name -> (name, Bson.int 7)) [ "l"; "texts"; "one" ]) in
  with_table (fun txn table ->
      let entries path =
        let taken = compare_entries txn table (Query.Key.spec ~name:"i" (d [ (path, Bson.int 1); ("one", Bson.int (-1)) ])) [ small; doc; small; doc ] in
        check_eq "all taken" ~show:string_of_int ~expected:4 ~got:taken
      in
      List.iter entries paths)
