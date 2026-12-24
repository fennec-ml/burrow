(* The documents for each of many keys, which are found together. *)
open Support

let show found = String.concat " | " (List.map (fun raws -> String.concat " " (List.map Raw.key raws)) (Array.to_list found))

(* any of them, in their order *)
let some all = Array.of_list (List.filter (let often = 1 + Random.int 8 in fun _ -> Random.int often = 0) all)

(* What is found for the first keys, and that these are all of them unless it was too much. *)
let check_found what ~most ~expected found =
  let n = Array.length found in
  let wrong why = fail (Printf.sprintf "%s: %s\n%s" what why (show found)) in
  Array.iteri (fun k raws -> if List.map Raw.key raws <> expected.(k) then wrong (Printf.sprintf "not what there is for key %d" k)) found;
  let bytes = Array.fold_left (List.fold_left (fun n (raw : Raw.t) -> n + raw.size)) 0 found in
  if n < Array.length expected && (n = 0 || most = max_int) then wrong (Printf.sprintf "only %d of %d" n (Array.length expected));
  (* it is seen after a call, which finds a megabyte or a few hundred of them *)
  if n < Array.length expected && bytes <= most && n + 1 < Array.length expected && Array.for_all (fun its -> List.compare_length_with its 300 < 0) expected then
    wrong "it ends too early"

let%test_unit "what there is for each key" =
  Random.init 5;
  with_table (fun txn records ->
      let entries = Option.get (L.dbi_open txn "entries" ~create:true) in
      let document n = Codec.encode (d [ ("_id", Bson.Int n); ("text", Bson.String (String.make (if n mod 97 = 0 then 5000 else n mod 50) 'x')) ]) in
      let ids = List.init 6000 key in
      List.iteri (fun n id -> L.put txn records id (document n)) ids;
      (* none, one, a few, or more than one call finds; and some end with the last byte there is *)
      let values = List.init 700 (Printf.sprintf "v%04d") @ [ "w\255"; "x\255\255"; "y" ] in
      let so_many k = match k mod 9 with 0 -> 0 | 1 | 2 | 3 -> 1 | 8 when k mod 200 = 8 -> 900 | n -> n in
      let next = ref 0 in
      let its = Hashtbl.create 700 in
      let fill k value =
        let n = so_many k in
        let mine = List.sort_uniq compare (List.init n (fun _ -> next := (!next + 1237) mod 6000; key !next)) in
        Hashtbl.replace its value mine;
        List.map (fun id -> (value, id)) mine
      in
      put_entries txn entries (List.concat (List.mapi fill values));
      let paces = ref 0 in
      let find ?(goes_on = true) ~entries ~most keys = paces := 0; Keyed.find txn { records; entries } ~pace:(fun () -> incr paces) ~most ~goes_on:(Fun.const goes_on) keys in
      for _ = 1 to 100 do
        let most = Random_bson.pick [ max_int; max_int; 0; 10_000; 1_000_000 ] in
        let keys = some values in
        check_found "by entries" ~most ~expected:(Array.map (Hashtbl.find its) keys) (find ~entries:(Some entries) ~most keys);
        let keys = some (List.init 6500 key) in
        let expected = Array.map (fun id -> if int_of_string id < 6000 then [ id ] else []) keys in
        check_found "by the keys of the records" ~most ~expected (find ~entries:None ~most keys)
      done;
      check "nothing for nobody" (find ~entries:(Some entries) ~most:max_int [||] = [||]);
      let some_of most goes_on = Array.to_list (Array.map List.length (find ~goes_on ~entries:(Some entries) ~most [| "v0002"; "v0008"; "v0209"; "v0210" |])) in
      check "all of what is begun" (some_of 10_000 true = [ 1; 900; 1; 1 ] && !paces >= 900 / 256);
      check "or nothing if that is too much" (some_of 10_000 false = [ 1 ] && !paces < 900 / 256);
      check "which is not asked otherwise" (some_of max_int false = [ 1; 900; 1; 1 ]);
      let is_damaged what key = check what (match find ~entries:(Some entries) ~most:max_int [| "y"; key |] with _ -> false | exception L.Damaged -> true) in
      put_entries txn entries [ ("z1", "nobody") ];
      is_damaged "an entry that leads nowhere" "z1";
      L.put txn entries "z2" "\000";
      is_damaged "or does not say where" "z2")
