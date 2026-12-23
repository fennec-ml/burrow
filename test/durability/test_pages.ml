(* The pages of the file, which Burrow uses again sooner than LMDB would: nobody may see one that is written anew. *)
include Hunt_unit

module Entries = Map.Make (String)

let rec remove path =
  if Sys.is_directory path then begin
    Array.iter (fun f -> remove (Filename.concat path f)) (Sys.readdir path);
    Unix.rmdir path
  end
  else Sys.remove path

let in_directory f =
  let dir = Unix.realpath (Filename.temp_dir "burrow-pages" "") in
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> Eio_main.run (fun _ -> f dir))

let opened ?durability dir f =
  let store = Store.open_ ?durability dir in
  Fun.protect ~finally:(fun () -> Store.close store) (fun () -> f store)

let with_store durability f =
  in_directory (fun dir ->
      opened ~durability dir (fun store -> f store (fun () -> In_channel.with_open_bin (Filename.concat dir "data.mdb") In_channel.input_all)))

let write store f =
  let txn = Store.begin_write store in
  let x = f txn (Store.db txn "t") in
  ignore (Store.commit txn);
  x

let content txn = Store.entries_of txn (Option.get (Store.existing txn "t")) Store.everything
let megabytes file = String.length (file ()) / 1_000_000
let levels f = List.iter f [ Store.No_sync; Relaxed; Full ]

(* ---- whatever happens ------------------------------------------------------------------------------------------------------ *)

(* anywhere, or behind all others and not far from there, as the ids of new documents are *)
let newest = ref 0

let key () =
  if Random.int 3 > 0 then Printf.sprintf "%04d" (Random.int 600)
  else begin
    newest := !newest + Random.int 2;
    Printf.sprintf "9%06d" (max 0 (!newest - if Random.bool () then 0 else Random.int 300))
  end

let value () = String.make (match Random.int 20 with 0 -> 4000 + Random.int 20_000 | 1 | 2 -> 1000 + Random.int 2000 | _ -> Random.int 200) (Char.chr (97 + Random.int 26))

let change txn table entries =
  if Random.int 3 = 0 then (let key = key () in ignore (Store.del txn table key); Entries.remove key entries)
  else (let key = key () and value = value () in Store.put txn table key value; Entries.add key value entries)

let rec times n f x = if n = 0 then x else times (n - 1) f (f x)

let some () = match Random.int 100 with 0 -> 2000 | 1 | 2 | 3 -> 200 | _ -> 1 + Random.int 3

let look (txn, expected) store =
  let found = Entries.of_seq (content txn) in
  Store.end_read store txn;
  if not (Entries.equal String.equal expected found) then fail "what somebody reads has changed"

let live store file ~steps =
  let entries = ref (write store (fun txn table -> times 500 (change txn table) Entries.empty)) in
  let readers = ref [] in
  for step = 1 to steps do
    entries := write store (fun txn table ->
        let was = !entries in
        if Random.int 200 = 0 then (Store.clear txn table; Entries.empty) else times (some ()) (change txn table) was);
    if Random.int 4 = 0 then readers := (Store.begin_read store, !entries) :: !readers;
    (* most stay for a short time, and some for a long one *)
    let go, stay = List.partition (fun _ -> Random.int 6 = 0) (List.filteri (fun k _ -> k < 8) !readers) in
    let rest = List.filteri (fun k _ -> k >= 8) !readers in
    let gone, long = List.partition (fun _ -> Random.int 300 = 0) rest in
    List.iter (fun reader -> look reader store) (go @ gone);
    readers := stay @ long;
    if step mod 500 = 0 then Whole.check_pages (file ())
  done;
  List.iter (fun reader -> look reader store) !readers;
  Whole.check_pages (file ())

let%test_unit "whoever reads sees what was there" [@budget "20s"] =
  Random.init 1;
  levels (fun level -> with_store level (live ~steps:(if level = Store.Full then 200 else 3000)))

(* ---- how large the file gets ------------------------------------------------------------------------------------------------ *)

let%test_unit "pages are full if what is written comes in order" =
  let full store size =
    let entries = 10_000 and value = String.make size 'a' in
    let bytes =
      write store (fun txn table ->
          Store.clear txn table;
          for k = 1 to entries do Store.put txn table (Printf.sprintf "%06d" k) value done;
          Store.bytes txn table)
    in
    100 * entries * (6 + size) / bytes
  in
  with_store Store.No_sync (fun store _ ->
      List.iter
        (fun (size, least) -> let full = full store size in if full < least then fail (Printf.sprintf "of %d bytes: %d %% of the pages, not %d" size full least))
        [ (1040, 76); (400, 88); (20, 70) ])

let small k = Printf.sprintf "%06d" (k * 7919 mod 20_000)
let fill store = write store (fun txn table -> for k = 0 to 19_999 do Store.put txn table (small k) (String.make 200 'a') done)
let one store k = write store (fun txn table -> Store.put txn table (small k) (String.make 200 (Char.chr (97 + (k mod 26)))))

let%test_unit "a reader that stays keeps what was there, and not all that is written after it came" =
  List.iter (fun level ->
      with_store level (fun store file ->
          fill store;
          let reader = Store.begin_read store in
          for k = 1 to 30_000 do one store k done;
          let size = megabytes file in
          check "nothing has changed for it" (Seq.for_all (fun (_, value) -> value.[0] = 'a') (content reader));
          Store.end_read store reader;
          if size > 40 then fail (Printf.sprintf "a file of 5 MB has %d MB now" size);
          Whole.check_pages (file ())))
    [ Store.No_sync; Relaxed ]

let%test_unit "the room of a large removal is used by small writes" =
  List.iter (fun level ->
      with_store level (fun store file ->
          fill store;
          fill store;
          write store Store.clear;
          Store.sync store;
          let before = megabytes file in
          for k = 1 to 20_000 do one store k done;
          (* until the disk has a state again, what was written before it is kept *)
          check "the file is as large as it was" (megabytes file <= if level = Store.Relaxed then 2 * before else before);
          Whole.check_pages (file ())))
    [ Store.No_sync; Relaxed ]

let%test_unit "large transactions take turns with the same pages" =
  with_store No_sync (fun store file ->
      fill store;
      fill store;
      let before = megabytes file in
      for _ = 1 to 20 do fill store done;
      check_eq "megabytes" ~show:string_of_int ~expected:before ~got:(megabytes file);
      Whole.check_pages (file ()))

(* ---- where the tables begin -------------------------------------------------------------------------------------------------- *)

let%test_unit "what a transaction knows of a table is not taken for another one" =
  in_directory (fun dir ->
      let names = [ "a"; "b" ] in
      opened dir (fun store ->
          let txn = Store.begin_write store in
          List.iter (fun name -> Store.put txn (Store.db txn name) name name) names;
          Store.confirm store (Store.commit txn));
      opened dir (fun store ->
          let found name txn = Store.get txn (Option.get (Store.existing txn name)) name in
          let show = Option.value ~default:"nothing" in
          (* a table that nobody has used yet is given up with its reader, and the next one gets its place *)
          check_eq "a" ~show ~expected:(Some "a") ~got:(Store.read store (found "a"));
          let txn = Store.begin_write store in
          check_eq "b, by the writer" ~show ~expected:(Some "b") ~got:(found "b" txn);
          ignore (Store.commit txn);
          check_eq "b" ~show ~expected:(Some "b") ~got:(Store.read store (found "b"));
          check_eq "a again" ~show ~expected:(Some "a") ~got:(Store.read store (found "a"))))

(* There are more of them than a transaction has a list for, and some use more than that. *)
let%test_unit "each of many tables is found where it is, whatever was used, given up or begun again before" =
  in_directory (fun dir ->
      Random.init 7;
      let name () = Printf.sprintf "t%d" (Random.int 400) and some () = match Random.int 20 with 0 -> 250 | n -> n mod 4 in
      let put txn there = let name = name () and value = value () in Store.put txn (Store.db txn name) "k" value; Entries.add name value there in
      let look txn there =
        let found name = Option.bind (Store.existing txn name) (fun table -> Store.get txn table "k") in
        for _ = 0 to some () do
          let name = name () in
          if found name <> Entries.find_opt name there then fail (name ^ " is another one, or not as it was")
        done
      in
      let within txn there =
        let child = Store.child txn in
        let after = times (some ()) (put child) there in
        look child after;
        if Random.bool () then (Store.commit_child child ~into:txn; after) else (Store.abort child; there)
      in
      let step store there =
        let txn = Store.begin_write store in
        let after = times (some ()) (put txn) there in
        let after = if Random.int 3 = 0 then within txn after else after in
        look txn after;
        let there = if Random.int 4 = 0 then (Store.abort txn; there) else (ignore (Store.commit txn); after) in
        Store.read store (fun txn -> look txn there; if Random.bool () then Store.read store (fun other -> look other there); look txn there);
        there
      in
      ignore (times 3 (fun there -> opened dir (fun store -> times 500 (step store) there)) Entries.empty))

let () = exit (run ())
