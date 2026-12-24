(* Entries that go down by their first values and up by the others, or up and down: against a list. *)
open Support

let encode turned v = let e = Query.Key_codec.encode v in if turned then Query.Key_codec.complement e else e
let is_in e (r : Scan.range) = r.lo <= e && match r.hi with None -> true | Some hi -> e < hi
let whole (values, id) = String.concat "" values ^ id

(* the first values, and the others with the id *)
let halves n (values, id) = (String.concat "" (List.filteri (fun i _ -> i < n) values), String.concat "" (List.filteri (fun i _ -> i >= n) values) ^ id)

let rec all scan ~most found =
  if Scan.at_end scan then List.concat (List.rev found)
  else
    let steps = if Random.int 3 = 0 then Some (1 + Random.int 90) else None in
    all scan ~most (Scan.next ?steps scan None ~most:(1 + Random.int most) :: found)

let%test_unit "groups of all sizes, each of them the other way around" =
  Random.init 30;
  let pick = Random_bson.pick and large = ref 0 and merged = ref 0 and inside = ref 0 in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "entries" ~create:true) in
      let ids = List.init 400 key in
      List.iter (fun id -> L.put txn table id (Codec.encode (d [ ("k", Bson.str id) ]))) ids;
      for _ = 1 to 150 do
        L.clear txn index;
        let turned = List.init (1 + Random.int 3) (fun _ -> Random.bool ()) in
        let values = List.map (fun _ -> List.init (pick [ 1; 2; 5; 40 ]) (fun _ -> Random_bson.value 1)) turned in
        let entries =
          List.init (pick [ 0; 20; 300; 1500 ]) (fun _ -> (List.map2 (fun down some -> encode down (pick some)) turned values, pick ids))
          |> List.filter (fun e -> String.length (whole e) < 1900)
          |> List.sort_uniq (fun a b -> compare (whole a) (whole b))
        in
        put_entries txn index (List.map (fun (values, id) -> (String.concat "" values, id)) entries);
        for _ = 1 to 40 do
          let n = 1 + Random.int (List.length turned) and backwards = Random.bool () and once = pick [ Scan.Never; If_several; Always ] in
          let any down some = encode down (pick (Random_bson.value 1 :: some)) in
          let rec pairs : string list -> Scan.range list = function
            | [ lo; _ ] when Random.int 4 = 0 -> [ { lo; hi = None } ]
            | lo :: hi :: rest -> { lo; hi = Some hi } :: pairs rest
            | _ -> []
          in
          let some_of any = pairs (List.sort_uniq compare (List.init (2 * Random.int 4) (fun _ -> any ()))) in
          let asked = if Random.bool () then [] else List.map2 (fun down some : Scan.value -> { turned = down; within = some_of (fun () -> any down some); place = None }) turned values in
          let fits (values, _) =
            let rec go (asked : Scan.value list) values =
              match (asked, values) with { within; _ } :: asked, e :: values -> (within = [] || List.exists (is_in e) within) && go asked values | _ -> true
            in
            go asked values
          in
          (* one run, which can end and begin in the middle of a group, or one for each of some first values, and these are merged *)
          let begins = if n = 1 || Random.bool () then [ "" ] else List.sort_uniq compare (List.map (encode (List.hd turned)) (List.hd values)) in
          (* and in some ranges nothing is asked of the values *)
          let cut start =
            let bound () = match entries with [] -> start | _ -> let e = whole (pick entries) in start ^ String.sub e 0 (Random.int (String.length e + 1)) in
            let all : Scan.range = { lo = start; hi = Query.Key_codec.successor start } and nothing_asked = Random.int 3 = 0 in
            let ranges =
              if Random.int 3 = 0 then [ all ]
              else List.filter (fun (r : Scan.range) -> Option.fold ~none:true ~some:(fun hi -> r.lo < hi) r.hi)
                  (List.map (fun (r : Scan.range) -> { r with hi = (match r.hi with None -> all.hi | hi -> hi) }) (some_of bound))
            in
            List.map (fun range -> (range, nothing_asked && Random.bool ())) ranges
          in
          let runs = List.map (fun start -> (start, cut start)) begins in
          let run (start, ranges) : Scan.run =
            { table = index; index = true; prefix = String.length start; ranges = (if backwards then List.rev ranges else ranges); values = asked; inside = [];
              turns = List.filteri (fun i _ -> i < n) turned }
          in
          let part : Scan.part = { backwards; runs = List.map run runs; certain = true; key = None } in
          let opened () = Scan.open_ txn ~records:table (how once) ~at_once:(1 + Random.int 256) [ part ] in
          let found_by (start, ranges) =
            let rest s = String.sub s (String.length start) (String.length s - String.length start) in
            let is_found e = List.exists (fun (range, nothing_asked) -> is_in (whole e) range && (nothing_asked || fits e)) ranges in
            List.filter_map (fun e -> if is_found e then let first, others = halves n e in Some ((rest first, others), snd e) else None) entries
          in
          let down a b = compare b a in
          let by ((a, x), _) ((b, y), _) = match (if backwards then down else compare) a b with 0 -> (if backwards then compare else down) x y | c -> c in
          let expected = List.map snd (List.sort by (List.concat_map found_by runs)) in
          let expected = if once = Never then expected else List.rev (List.fold_left (fun l id -> if List.mem id l then l else id :: l) [] expected) in
          let show = String.concat " " in
          let scan = opened () in
          let got = List.map Raw.key (all scan ~most:(pick [ 3; 100 ]) []) in
          Scan.close scan;
          check_eq (Printf.sprintf "%d entries, %d first values, %d runs, %s" (List.length entries) n (List.length runs) (if backwards then "backwards" else "forwards")) ~show ~expected ~got;
          (* the first ones, from those behind some *)
          let skip = Random.int 50 and most = Random.int 30 in
          let scan = opened () in
          let rec pass n = if n > 0 && not (Scan.at_end scan) then pass (n - Scan.skip scan ~most:n) in
          pass skip;
          let rec first most found =
            if most = 0 || Scan.at_end scan then List.concat (List.rev found) else let some = Scan.next scan None ~most in first (most - List.length some) (some :: found)
          in
          let got = List.map Raw.key (first most []) and read = Array.fold_left ( + ) 0 (Scan.passed scan) in
          Scan.close scan;
          check_eq "a few of them" ~show ~expected:(List.filteri (fun i _ -> i >= skip && i < skip + most) expected) ~got;
          if List.compare_length_with runs 1 > 0 && expected <> [] then incr merged;
          if asked <> [] && List.exists (fun (_, ranges) -> List.exists snd ranges) runs && expected <> [] then incr inside;
          if List.length expected > 200 && most > 0 && read < List.length expected then incr large
        done
      done);
  check (Printf.sprintf "%d were merged, of %d not all was read, and in %d not everything was asked" !merged !large !inside) (!merged > 300 && !large > 300 && !inside > 300)
