(* What has changed in a table between two states, found by the pages that they share, beside a comparison of all that is in them. *)
open Support

module Names = Map.Make (String)

let with_store f =
  eio (fun _ ->
      let dir = directory () in
      Unix.mkdir dir 0o700;
      let store = Store.open_ ~durability:No_sync dir in
      Fun.protect ~finally:(fun () -> Store.close store) (fun () -> f store))

let write store f = let txn = Store.begin_write store in let v = f txn in ignore (Store.commit txn); v

(* a table that was made later is not known to the state *)
let all txn table = try Names.of_seq (Store.entries_of txn table Store.everything) with Burrow_lmdb.Error (22, _) -> Names.empty
let of_side (txn, table) = Option.fold ~none:Names.empty ~some:(all txn) table
let compared was now = Names.bindings (Names.merge (fun _ a b -> if a = b then None else Some (a, b)) (of_side was) (of_side now))

let found was now =
  match Store.between ~was ~now with
  | None -> []
  | Some (changes, close) ->
    let key a b = Raw.key (Option.get (if a = None then b else a)) in
    let rec go () =
      match List.map (fun (a, b) -> (key a b, (Option.map Raw.document a, Option.map Raw.document b))) (Between.next changes) with [] -> [] | some -> some @ go ()
    in
    let all = go () in
    close ();
    all

let show changes =
  let one = function None -> "nothing" | Some text -> Printf.sprintf "%d bytes" (String.length text) in
  String.concat "\n" (List.map (fun (key, (a, b)) -> Printf.sprintf "%s: %s -> %s" key (one a) (one b)) changes)

let text () = String.init (match Random.int 20 with 0 -> 3000 + Random.int 20_000 | 1 | 2 -> 500 + Random.int 1000 | _ -> Random.int 60) (fun _ -> Char.chr (97 + Random.int 26))

(* a few here and there, many beside each other, and nearly all *)
let change txn table =
  let key n = Printf.sprintf "%05d" n in
  let some f = let from = Random.int 5000 in for n = from to from + Random.int (if Random.int 3 = 0 then 3000 else 30) do f (key n) done in
  match Random.int 12 with
  | 0 | 1 | 2 | 3 -> for _ = 0 to Random.int 10 do Store.put txn table (key (Random.int 5000)) (text ()) done
  | 4 | 5 | 6 -> some (fun key -> Store.put txn table key (text ()))
  | 7 | 8 | 9 -> some (fun key -> ignore (Store.del txn table key))
  | 10 -> ()
  | _ -> if Random.int 4 = 0 then Store.clear txn table

let compare_ what was now = check_eq what ~show ~expected:(compared was now) ~got:(found was now)

let one_after_the_other seed =
  Random.init seed;
  with_store (fun store ->
      let first = Store.begin_read store in
      let table, other = write store (fun txn -> (Store.db txn "t", Store.db txn "other")) in
      let states = ref [ first ] in
      for _ = 1 to 40 do
        write store (fun txn -> change txn table; change txn other);
        let now = Store.begin_read store in
        let was = (List.nth !states (Random.int (List.length !states)), Some table) and is = (now, Some table) in
        compare_ "forwards" was is;
        compare_ "and back" is was;
        compare_ "another table has taken its place" was (now, Some other);
        compare_ "none was there" (fst was, None) is;
        compare_ "none is there" was (now, None);
        states := now :: !states
      done;
      check "nothing between a state and itself" (Store.between ~was:(first, Some table) ~now:(first, Some table) = None);
      List.iter (Store.end_read store) !states)

let%test_unit "random writes" = for seed = 1 to 6 do one_after_the_other seed done

let%test_unit "what is not wanted any more is closed with the transaction" =
  with_store (fun store ->
      let table = write store (fun txn -> let table = Store.db txn "t" in for n = 0 to 999 do Store.put txn table (string_of_int n) "x" done; table) in
      let was = Store.begin_read store in
      write store (fun txn -> Store.clear txn table);
      let now = Store.begin_read store in
      let changes, close = Option.get (Store.between ~was:(was, Some table) ~now:(now, Some table)) in
      check "some of them" (List.length (Between.next changes) = 64);
      Store.end_read store was;
      close ();
      Store.end_read store now)

let () = exit (run ())
