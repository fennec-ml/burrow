(* The table layer: ranges both ways, transactions that see nothing of each other, and no harm from errors. *)
open Support

let with_store f =
  eio (fun _ ->
      let dir = directory () in
      Unix.mkdir dir 0o700;
      let store = Store.open_ ~durability:No_sync dir in
      Fun.protect ~finally:(fun () -> Store.close store) (fun () -> f store))

let write store f =
  let txn = Store.begin_write store in
  match f txn with v -> ignore (Store.commit txn); v | exception e -> Store.abort txn; raise e

let letters = [ "a"; "b"; "ba"; "c"; "d" ]

let filled store =
  write store (fun txn ->
      let t = Store.db txn "t" in
      List.iter (fun k -> Store.put txn t k (String.uppercase_ascii k)) letters;
      t)

let%test_unit "ranges, forwards and backwards" =
  with_store (fun store ->
      let t = filled store in
      let scan ?rev lo hi = Store.read store (fun txn -> List.of_seq (Seq.map fst (Store.entries_of txn t ?rev { lo; hi }))) in
      let is what expected got = check_eq what ~show:(String.concat " ") ~expected ~got in
      is "all" letters (scan "" None);
      is "all, back" (List.rev letters) (scan ~rev:true "" None);
      is "b to c" [ "b"; "ba" ] (scan "b" (Some "c"));
      is "b to c, back" [ "ba"; "b" ] (scan ~rev:true "b" (Some "c"));
      is "between keys" [ "ba"; "c" ] (scan "b\000" (Some "cc"));
      is "back from beyond the last" [ "d" ] (scan ~rev:true "cc" (Some "z"));
      is "nothing there" [] (scan "x" None);
      Store.read store (fun txn ->
          let about lo hi = Store.estimate txn t { lo; hi } in
          check_eq "of so few the estimate is right" ~show:(fun (a, b) -> Printf.sprintf "%d %d" a b) ~expected:(3, 5) ~got:(about "b" (Some "d"), about "" None);
          check_eq "entries" ~show:string_of_int ~expected:5 ~got:(Store.entries txn t)))

let%test_unit "a table of many entries, to its end" =
  with_store (fun store ->
      let all = List.init 20_000 (Printf.sprintf "%05d") in
      let t = write store (fun txn -> let t = Store.db txn "t" in List.iter (fun k -> Store.put txn t k k) all; t) in
      let read ?rev ?most () = Store.read store (fun txn -> List.of_seq (Seq.map fst (Store.entries_of txn t ?rev ?most Store.everything))) in
      check "forwards" (read () = all);
      check "backwards" (read ~rev:true () = List.rev all);
      check "the first of them" (read ~most:777 () = List.filteri (fun i _ -> i < 777) all))

let%test_unit "records of any size, at any place" =
  with_store (fun store ->
      for seed = 1 to 12 do
        Random.init seed;
        write store (fun txn ->
            let t = Store.db txn (string_of_int seed) in
            (* now and then what is put into a page fills it to the last byte *)
            let size () = if Random.int 10 = 0 then Random.int 8000 else Random.int 60 in
            for _ = 1 to 3000 do Store.put txn t (Printf.sprintf "%05d" (Random.int 5000)) (String.make (size ()) 'x') done)
      done)

(* A page of 4 KB or of 16 has small records and then larger ones, and gets another one for which its second half has room only if
   somebody forgets that an odd size takes one byte more. *)
let%test_unit "a page of odd sizes is split where both halves fit" =
  with_store (fun store ->
      let split page =
        let small = 18 and large = 54 and room = page - 24 in
        let half = room / (small + large) in
        write store (fun txn ->
            let t = Store.db txn (string_of_int page) in
            let put n size = Store.put txn t (Printf.sprintf "%05d" n) (String.make size 'x') in
            for n = 0 to half - 1 do put (2 * n) 1 done;
            for n = half to (2 * half) - 1 do put (2 * n) (large - small + 1) done;
            put ((2 * half) + 21) (room - (half * large) + half - 16);
            check_eq "all of them are there" ~show:string_of_int ~expected:((2 * half) + 1) ~got:(Store.entries txn t))
      in
      List.iter split [ 4096; 16384 ])

let%test_unit "a reader keeps its state, and is used again" =
  with_store (fun store ->
      let t = filled store in
      Store.read store (fun txn ->
          let first = Store.id txn in
          write store (fun w -> Store.put w t "a" "new"; check "the next number" (Store.id w = first + 1));
          check "still the old one" (Store.get txn t "a" = Some "A");
          Store.read store (fun txn -> check "another sees the new one" (Store.get txn t "a" = Some "new")));
      Store.read store (fun txn -> check "and so does the first the next time" (Store.get txn t "a" = Some "new")))

let%test_unit "a child fails alone" =
  with_store (fun store ->
      let t = filled store in
      write store (fun w ->
          let c = Store.child w in
          Store.put c t "x" "1";
          Store.abort c;
          let c = Store.child w in
          check "added" (Store.add c t "y" "2");
          check "not twice" (not (Store.add c t "y" "3"));
          Store.commit_child c ~into:w);
      Store.read store (fun txn -> check "only the second" (Store.get txn t "x" = None && Store.get txn t "y" = Some "2")))

(* A scan begins where the estimate has been. A write moves what lies there, and then it has to look for the beginning. *)
let%test_unit "what is written between an estimate and a scan is found" =
  with_store (fun store ->
      Random.init 9;
      let name n = Printf.sprintf "%05d" n in
      let some txn t = Store.put txn t (name (Random.int 6000)) (String.make (Random.int 60) 'x') in
      let t = write store (fun txn -> let t = Store.db txn "t" in for _ = 1 to 6000 do some txn t done; t) in
      let other = write store (fun txn -> let t = Store.db txn "other" in for _ = 1 to 6000 do some txn t done; t) in
      let keys txn ?(t = t) rev range =
        let scan, close = Store.walk txn t ~rev range in
        let rec go found = if Scan.at_end scan then List.concat (List.rev found) else go (List.map Raw.key (Scan.next scan None ~most:100) :: found) in
        let found = go [] in
        close ();
        found
      in
      let looked_at txn what change =
        let from = Random.int 6000 in
        let range = { Store.lo = name from; hi = Some (name (from + Random.int 300)) } and rev = Random.bool () in
        ignore (Store.estimate txn t range);
        change from;
        (* another value of the same range is looked for *)
        let is what t =
          let expected = keys txn ~t rev { range with lo = range.lo } and got = keys txn ~t rev range in
          check_eq (Printf.sprintf "%s, %s, backwards %b" what (name from) rev) ~show:(String.concat " ") ~expected ~got
        in
        is what t;
        is "another table" other;
        if Random.int 10 = 0 then check_eq "another range" ~show:string_of_int ~expected:(Store.entries txn t) ~got:(List.length (keys txn rev Store.everything))
      in
      let near from = name (from + Random.int 100) in
      let changes txn from =
        for _ = 0 to Random.int 9 do
          match Random.int 3 with
          | 0 -> Store.put txn t (near from) (String.make (Random.int 90) 'y')
          | 1 -> ignore (Store.add txn t (near from) "new")
          | _ -> ignore (Store.del txn t (near from))
        done
      in
      let in_child txn ~ends from = let child = Store.child txn in changes child from; ends child in
      for k = 1 to 60 do
        let txn = Store.begin_write store in
        for _ = 1 to 20 do
          looked_at txn "nothing written" ignore;
          looked_at txn "written" (changes txn);
          looked_at txn "a child that commits" (in_child txn ~ends:(Store.commit_child ~into:txn));
          looked_at txn "a child that does not" (in_child txn ~ends:Store.abort);
          looked_at txn "a table" (fun _ -> some txn (Store.db txn (Printf.sprintf "t%d" k)))
        done;
        looked_at txn "emptied" (fun _ -> Store.clear txn t);
        if k mod 2 = 0 then Store.abort txn else begin for _ = 1 to 6000 do some txn t done; ignore (Store.commit txn) end;
        Store.read store (fun txn -> for _ = 1 to 20 do looked_at txn "read" (fun from -> write store (fun other -> changes other from)) done)
      done;
      let range = { Store.lo = name 100; hi = None } in
      let over = Store.read store (fun txn -> ignore (Store.estimate txn t range); txn) in
      check_raises "when it is over" (function Burrow_lmdb.Error _ -> true | _ -> false) (fun () -> keys over false range))

let%test_unit "a scan that is left early, or by an exception, leaves nothing open" =
  with_store (fun store ->
      let t = filled store in
      for _ = 1 to 2000 do
        Store.read store (fun txn -> ignore (Seq.uncons (Store.entries_of txn t Store.everything)));
        try Store.read store (fun txn -> Seq.iter (fun _ -> raise Exit) (Store.entries_of txn t Store.everything)) with Exit -> ()
      done)

(* Tables have numbers in the order in which they are opened. One that does not know the last of them would give its number to another. *)
let%test_unit "what a transaction holds is let go once, in any order" =
  with_store (fun store ->
      for seed = 1 to 200 do
        Random.init seed;
        let gone = Array.make 12 0 in
        let hold txn k = Store.hold txn (fun () -> gone.(k) <- gone.(k) + 1) in
        let let_go some = for _ = 1 to Random.int 8 do let k, release = List.nth some (Random.int 6) in release (); check "at once" (gone.(k) = 1) done in
        let mine, its =
          Store.read store (fun txn ->
              let mine = List.init 6 (fun k -> (k, hold txn k)) in
              let_go mine;
              let before = Array.copy gone in
              let its = Store.briefly txn (fun () -> let its = List.init 6 (fun k -> (6 + k, hold txn (6 + k))) in let_go its; its) in
              check "those of a part of it at the end of that, and no others" (gone = Array.mapi (fun k n -> if k < 6 then n else 1) before);
              let_go mine;
              (mine, its))
        in
        check "all of them at its end" (Array.for_all (( = ) 1) gone);
        List.iter (fun (_, release) -> release ()) (mine @ its);
        check "and none again" (Array.for_all (( = ) 1) gone)
      done)

let%test_unit "who does not know all tables opens none" =
  let dir = directory () in
  let within f = let store = Store.open_ ~durability:No_sync dir in Fun.protect ~finally:(fun () -> Store.close store) (fun () -> f store) in
  within (fun store -> write store (fun txn -> List.iter (fun name -> Store.put txn (Store.db txn name) "name" name) [ "a"; "b" ]));
  within (fun store ->
      let find name txn = Option.get (Store.existing txn name) in
      let early = Store.begin_read store in
      let a = write store (find "a") in
      let refused what f = check_raises what (function Burrow_lmdb.Error _ -> true | _ -> false) f in
      check "it does not" (not (Store.knows_tables early));
      refused "and opens none" (fun () -> find "b" early);
      Store.end_read store early;
      let alone = Store.read store (find "b") in
      refused "it was good for that one" (fun () -> Store.read store (fun txn -> Store.get txn alone "name"));
      let b = Store.read store (fun txn -> let b = find "b" txn in Store.share_tables txn; b) in
      let its table = Store.read store (fun txn -> Store.get txn table "name") in
      check "each has its own" (its a = Some "a" && its b = Some "b"))

(* some are given up, and leave a place among those that are open *)
let%prop "a name leads to its own table, whoever was given up before" [@count 60] =
  let open Hunt_prop in
  let work = Gen.(pair bool (list_size (int_range 1 30) (int_range 0 1500))) in
  forall ~print:Print.(list (pair bool (list int))) Gen.(list_size (int_range 1 12) work) @@ fun all ->
  let name n = Printf.sprintf "documents:%d" n and dir = directory () in
  let within f = let store = Store.open_ ~durability:No_sync ~max_dbs:2000 dir in Fun.protect ~finally:(fun () -> Store.close store) (fun () -> f store) in
  let are_right store there =
    Store.read store (fun txn ->
        List.for_all (fun n -> Option.bind (Store.existing txn (name n)) (fun t -> Store.get txn t "name") = if List.mem n there then Some (name n) else None) (List.concat_map snd all))
  in
  let there =
    within (fun store ->
        let one there (is_kept, names) =
          let txn = Store.begin_write store in
          List.iter (fun n -> Store.put txn (Store.db txn (name n)) "name" (name n)) names;
          if is_kept then ignore (Store.commit txn) else Store.abort txn;
          let there = if is_kept then names @ there else there in
          if are_right store there then there else failwith "while it is open"
        in
        List.fold_left one [] all)
  in
  within (fun store -> are_right store there)

let%test_unit "readers in several domains" =
  with_store (fun store ->
      let t = filled store in
      let read () = for _ = 1 to 5000 do Store.read store (fun txn -> if Store.get txn t "c" <> Some "C" then failwith "lost") done in
      List.iter Domain.join (List.init 3 (fun _ -> Domain.spawn read)))

let%test_unit "several domains read in one state, and it is given back once" =
  with_store (fun store ->
      let t = filled store in
      for round = 1 to 40 do
        let at = Store.begin_read store and is_ended = Atomic.make false and began = Atomic.make 0 in
        let read () =
          let one n = if n = 100 then Atomic.incr began; Store.go_on store at (fun txn -> if Store.get txn t "c" <> Some "C" then failwith "lost") in
          try for n = 1 to 1000 do one n done with Invalid_argument _ when Atomic.get is_ended -> ()
        in
        let readers = List.init 3 (fun _ -> Domain.spawn read) in
        (* every other time while they are in the middle of it *)
        if round mod 2 = 0 then while Atomic.get began < 3 do Domain.cpu_relax () done else List.iter Domain.join readers;
        Atomic.set is_ended true;
        check "nobody is left in it" (round mod 2 = 0 || not (Store.is_used at));
        Store.end_read store at;
        if round mod 2 = 0 then List.iter Domain.join readers;
        ignore (Store.write store (fun txn -> Store.put txn t "z" (string_of_int round)))
      done)

(* A process removes it, and another one makes it again: it is there, and was not a moment ago. *)
let%test_unit "it is opened while others remove the directory and make it again" =
  let dir = Filename.concat (directory ()) "db" and is_over = Atomic.make false in
  let rec change () =
    (try Unix.rmdir dir with Unix.Unix_error _ -> ());
    (try Unix.mkdir dir 0o700 with Unix.Unix_error _ -> ());
    if not (Atomic.get is_over) then change ()
  in
  let others = List.init 2 (fun _ -> Domain.spawn change) in
  let there_and_gone () = let store = Store.open_ ~durability:No_sync dir in check "gone" (Store.destroy store ~next:(Store.newest store + 1)) in
  Fun.protect (fun () -> eio (fun _ -> for _ = 1 to 60 do there_and_gone () done)) ~finally:(fun () -> Atomic.set is_over true; List.iter Domain.join others)

let%test_unit "a full map refuses the write and nothing else" =
  eio (fun _ ->
      let dir = directory () in
      Unix.mkdir dir 0o700;
      let store = Store.open_ ~map_size:(4 lsl 20) ~durability:No_sync dir in
      let t = write store (fun txn -> Store.db txn "t") in
      let big = String.make 200_000 'x' in
      let rec go n = match write store (fun txn -> Store.put txn t (string_of_int n) big) with () -> go (n + 1) | exception Store.Full_disk -> n in
      let n = go 0 in
      check "some went in" (n > 0);
      Store.read store (fun txn -> check_eq "all of them are there" ~show:string_of_int ~expected:n ~got:(Store.entries txn t));
      write store (fun txn -> Store.clear txn t);
      write store (fun txn -> Store.put txn t "again" big);
      Store.close store)

(* ---- a file that outgrows its addresses ------------------------------------------------------------ *)

(* One that can have a gigabyte begins with the addresses for one megabyte. *)
let growing dir = Store.open_ ~map_size:(1 lsl 30) ~durability:No_sync dir
let key = Printf.sprintf "%06d"
let value n = String.make 4000 (Char.chr (97 + (n mod 26)))
let fill store t from until = write store (fun txn -> for n = from to until - 1 do Store.put txn t (key n) (value n) done)
let is_whole txn t n = Store.entries txn t = n && Seq.for_all2 (fun n (k, v) -> k = key n && v = value n) (Seq.ints 0) (Store.entries_of txn t Store.everything)

let%test_unit "a file outgrows its addresses, while others read" =
  let dir = directory () in
  Unix.mkdir dir 0o700;
  let store = growing dir in
  let t = write store (fun txn -> Store.db txn "t") in
  fill store t 0 100;
  let over = Atomic.make false in
  let read () =
    while not (Atomic.get over) do
      Store.read store (fun txn -> let n = Random.int (Store.entries txn t) in if Store.get txn t (key n) <> Some (value n) then failwith (key n))
    done
  in
  let readers = List.init 2 (fun _ -> Domain.spawn read) in
  Store.read store (fun old ->
      let half = Seq.drop 50 (Store.entries_of old t Store.everything) in
      for k = 1 to 19 do fill store t (k * 100) ((k + 1) * 100) done;
      fill store t 2000 6000;
      check "whoever began before has what was there" (is_whole old t 100 && Seq.length half = 50));
  Atomic.set over true;
  List.iter Domain.join readers;
  check "it is all there" (Store.read store (fun txn -> is_whole txn t 6000));
  Store.close store;
  let store = growing dir in
  let t = write store (fun txn -> Store.db txn "t") in
  check "also when it is opened anew" (Store.read store (fun txn -> is_whole txn t 6000));
  Store.close store

let%test_unit "a record is larger than all the addresses there are" =
  let dir = directory () in
  Unix.mkdir dir 0o700;
  let store = growing dir in
  let large = String.make (16 lsl 20) 'x' in
  let t = write store (fun txn -> let t = Store.db txn "t" in Store.put txn t "large" large; t) in
  check "it is there" (Store.read store (fun txn -> Store.get txn t "large" = Some large));
  Store.close store

let other =
  again "fill" (fun dir what ->
      let from, until = Scanf.sscanf what "%d %d" (fun from until -> (from, until)) in
      let store = growing dir in
      fill store (write store (fun txn -> Store.db txn "t")) from until;
      Store.close store)

let%test_unit "a file outgrows its addresses because of another process" =
  let dir = directory () in
  Unix.mkdir dir 0o700;
  let store = growing dir in
  let t = write store (fun txn -> Store.db txn "t") in
  let filled_by_another from until =
    let pid = other dir (Printf.sprintf "%d %d" from until) in
    let rec ended () = match Unix.waitpid [] pid with _, status -> status | exception Unix.Unix_error (EINTR, _, _) -> ended () in
    check "it ended well" (ended () = WEXITED 0)
  in
  filled_by_another 0 1000;
  check "to read" (Store.read store (fun txn -> is_whole txn t 1000));
  filled_by_another 1000 5000;
  fill store t 5000 5100;
  check "and to write" (Store.read store (fun txn -> is_whole txn t 5100));
  Store.close store
