(* Who reads from a slow disk asks for all that will be needed before waiting for any of it, and for nothing else. Who finds everything in memory loses no
   time by looking for it. The disk is the one of recorder.ml, where what was not asked for is far, and each look at the clock says that it took long. *)
include Hunt_unit

let () = Recorder.forget ()

let with_directory f =
  let dir = Filename.temp_dir "burrow-ahead" "" in
  Fun.protect (fun () -> f dir (fun () -> In_channel.with_open_bin (Filename.concat dir "data.mdb") In_channel.input_all)) ~finally:(fun () ->
      Array.iter (fun name -> Sys.remove (Filename.concat dir name)) (Sys.readdir dir);
      Unix.rmdir dir)

let with_store f =
  with_directory (fun dir file ->
      Eio_main.run (fun _ ->
          let store = Store.open_ ~durability:No_sync dir in
          Fun.protect (fun () -> f store file) ~finally:(fun () -> Recorder.reading Quick; Store.close store)))

let write store f =
  let txn = Store.begin_write store in
  match f txn with v -> ignore (Store.commit txn); v | exception e -> Store.abort txn; raise e

let with_disk how f =
  Recorder.reading how;
  let found = f () in
  let asked = Recorder.asked () and looks = Recorder.looks () in
  Recorder.reading Quick;
  (found, asked, looks)

(* A record says at its beginning which one it is, and its key does. *)
let key n = Printf.sprintf "k%06d" n
let record size n = Printf.sprintf "<%06d" n ^ String.make (size - 7) '.'
let number k = int_of_string ("0u" ^ String.sub k 1 6)
let shuffled n = let a = Array.init n Fun.id in Array.shuffle ~rand:Random.int a; a
let table store name size order = write store (fun txn -> let t = Store.db txn name in Array.iter (fun n -> Store.put txn t (key n) (record size n)) order; t)
let range a b : Store.range = { lo = key a; hi = Some (key b) }

let through txn t ?(rev = false) range =
  let scan, close = Store.walk txn t ~at_once:256 ~rev range in
  let rec go all = if Scan.at_end scan then List.rev all else go (List.rev_append (List.map (fun raw -> (Raw.key raw, Raw.document raw)) (Scan.next scan None ~most:256)) all) in
  Fun.protect ~finally:close (fun () -> go [])

let page = 4096
let pages_of at size = List.init (((at + size - 1) / page) - (at / page) + 1) (fun k -> (at / page) + k)
let times = Hashtbl.create 4096

(* The records that are [wanted] lie in some pages, for one transaction has written all of the file. Those were asked for, but for [few], and [more] others
   were, or the same once more. *)
let check_asked what ~size ~few ~more ~wanted file asked =
  let needed = Hashtbl.create 4096 in
  let is_record at = file.[at] = '<' && Option.fold (int_of_string_opt ("0u" ^ String.sub file (at + 1) 6)) ~none:false ~some:wanted in
  for at = 0 to String.length file - size do if is_record at then List.iter (fun p -> Hashtbl.replace needed p ()) (pages_of at size) done;
  Hashtbl.reset times;
  Array.iter (fun (at, size) -> List.iter (fun p -> Hashtbl.replace times p (1 + Option.value ~default:0 (Hashtbl.find_opt times p))) (pages_of at size)) asked;
  let count f table = Hashtbl.fold (fun p v n -> if f p v then n + 1 else n) table 0 in
  let missed = count (fun p () -> not (Hashtbl.mem times p)) needed in
  let others = count (fun p _ -> not (Hashtbl.mem needed p)) times + Hashtbl.fold (fun _ k n -> n + k - 1) times 0 in
  check (Printf.sprintf "%s: %d of %d pages were not asked for" what missed (Hashtbl.length needed)) (missed <= few);
  check (Printf.sprintf "%s: %d more than these %d were" what others (Hashtbl.length needed)) (others <= more)

let orders = [ ("in order", fun n -> Array.init n Fun.id); ("by chance", shuffled) ]
let directions = [ ("", false); ("backwards, ", true) ]

(* If they lie anywhere, what is between two that lie close together is read with them, and that is asked for once more when its turn comes. *)
let some_more = function "in order" -> 40 | _ -> 2_000

let%test_unit "a way through a table: its leaves, once" =
  Random.init 5;
  let n = 60_000 and size = 60 in
  List.iter
    (fun (order, in_order) ->
      with_store (fun store file ->
          let t = table store "t" size (in_order n) in
          let file = file () in
          Store.read store (fun txn ->
              List.iter
                (fun (way, rev) ->
                  let all, asked, _ = with_disk Far (fun () -> through txn t ~rev Store.everything) in
                  check "all are there" (List.map (fun (k, _) -> number k) all = List.init n (fun k -> if rev then n - 1 - k else k));
                  check_asked (way ^ order) ~size ~few:17 ~more:(some_more order) ~wanted:(fun _ -> true) file asked)
                directions)))
    orders

let%test_unit "and only as far as the range goes" =
  let n = 60_000 and size = 60 in
  with_store (fun store file ->
      let t = table store "t" size (Array.init n Fun.id) in
      let file = file () in
      Store.read store (fun txn ->
          List.iter
            (fun (a, b) ->
              List.iter
                (fun (way, rev) ->
                  let found, asked, _ = with_disk Far (fun () -> List.length (through txn t ~rev (range a b))) in
                  check_eq "all of the range" ~show:string_of_int ~expected:(b - a) ~got:found;
                  check_asked (Printf.sprintf "%s%d to %d" way a b) ~size ~few:17 ~more:40 ~wanted:(fun n -> n >= a && n < b) file asked)
                directions)
            [ (0, 7_000); (20_000, 50_000); (53_000, n) ];
          let _, asked, looks = with_disk Far (fun () -> through txn t (range 30_000 30_300)) in
          check "for a few leaves nobody is asked at all" (asked = [||] && looks = 0)))

let%test_unit "documents that have pages of their own: all of these" =
  Random.init 6;
  let n = 4_000 and size = 6_000 and a = 1_000 and b = 3_000 in
  List.iter
    (fun (order, in_order) ->
      with_store (fun store file ->
          let t = table store "t" size (in_order n) in
          let file = file () in
          Store.read store (fun txn ->
              List.iter
                (fun (way, rev) ->
                  let found, asked, _ = with_disk Far (fun () -> List.length (through txn t ~rev (range a b))) in
                  check_eq "all of the range" ~show:string_of_int ~expected:(b - a) ~got:found;
                  check_asked (way ^ order) ~size ~few:4 ~more:(some_more order) ~wanted:(fun n -> n >= a && n < b) file asked)
                directions)))
    orders

(* The pages that lead to them are asked for as well. *)
let%test_unit "documents that are looked up: each of them" =
  let by n = n * 7919 mod 100_003 in
  let doc size n = Bson.doc [ ("_id", Bson.int n); ("by", Bson.int (by n)); ("text", Bson.str (record size n)) ] in
  List.iter
    (fun (n, size) ->
      with_directory (fun dir file ->
          Eio_main.run (fun _ ->
              Eio.Switch.run (fun sw ->
                  let db = Engine.open_ ~sw ~durability:No_sync dir in
                  let c = Engine.collection db "c" and wanted n = by n < 2_000 in
                  Engine.ensure_index db c ~name:"by" ~keys:(Bson.doc [ ("by", Bson.int 1) ]) ~unique:false ~sparse:false;
                  ignore (Engine.insert_many db c (List.init n (doc size)));
                  let found, asked, _ = with_disk Far (fun () -> List.length (Engine.find db c (Bson.doc [ ("by", Bson.doc [ ("$lt", Bson.int 2_000) ]) ]))) in
                  check_eq "all of the range" ~show:string_of_int ~expected:(List.length (List.filter wanted (List.init n Fun.id))) ~got:found;
                  check_asked (Printf.sprintf "documents of %d bytes" size) ~size ~few:3 ~more:(3 * found) ~wanted (file ()) asked))))
    [ (100_000, 200); (10_000, 6_000) ]

(* One of fifty counts, and that only the documents say. As many are asked for at once as it takes to find those that are missing. *)
let%test_unit "a few that are looked for among many" =
  let n = 6_000 and size = 6_000 in
  let doc n = Bson.doc [ ("_id", Bson.int n); ("a", Bson.int (n mod 2)); ("by", Bson.int (n * 7919 mod 10_007)); ("open", Bson.bool (n mod 50 < 2)); ("text", Bson.str (record size n)) ] in
  with_directory (fun dir _ ->
      Eio_main.run (fun _ ->
          Eio.Switch.run (fun sw ->
              let db = Engine.open_ ~sw ~durability:No_sync dir in
              let c = Engine.collection db "c" and up = Bson.int 1 in
              Engine.ensure_index db c ~name:"i" ~keys:(Bson.doc [ ("a", up); ("by", up) ]) ~unique:false ~sparse:false;
              ignore (Engine.insert_many db c (List.init n doc));
              let look what sort =
                let effort = Effort.make () in
                let found, _, looks =
                  with_disk Far (fun () -> Engine.find db ~effort ~hint:"i" ~sort:(Bson.doc sort) ~limit:20 c (Bson.doc [ ("a", up); ("open", Bson.bool true) ]))
                in
                let documents = Effort.documents effort in
                check_eq what ~show:string_of_int ~expected:20 ~got:(List.length found);
                check (Printf.sprintf "%s: %d looks for %d documents" what looks documents) (documents > 200 && looks <= documents / 2)
              in
              look "in any order" [];
              look "in that of the index" [ ("by", up) ];
              look "sorted by what the entries have" [ ("by", Bson.int (-1)); ("_id", up) ];
              look "sorted by more than that" [ ("by", up); ("text", up) ];
              look "sorted by something else" [ ("text", up) ])))

(* Each of them reads a piece somewhere, and so the leaves are asked for by whoever knows where the next pieces are. One alone has begun it, and what has been
   asked for by then is asked for again: no more than are on their way for one at a time, which are 512, and a few where two pieces meet. *)
let%test_unit "a calculation that is shared out: the leaves of all pieces, once" =
  let n = 200_000 and size = 100 and k = 7 in
  let doc n = Bson.doc [ ("_id", Bson.int n); ("a", Bson.int (n mod k)); ("text", Bson.str (record size n)) ] in
  let count = Bson.doc [ ("$group", Bson.doc [ ("_id", Bson.str "$a"); ("n", Bson.doc [ ("$sum", Bson.int 1) ]) ]) ] in
  let most = Helpers.most () in
  Fun.protect ~finally:(fun () -> Helpers.use most) @@ fun () ->
  Helpers.use 3;
  with_directory (fun dir file ->
      Eio_main.run (fun _ ->
          Eio.Switch.run (fun sw ->
              let db = Engine.open_ ~sw ~durability:No_sync dir in
              let c = Engine.collection db "c" in
              ignore (Engine.insert_many db c (List.init n doc));
              let found, asked, _ = with_disk Far (fun () -> Engine.aggregate db c [ count ]) in
              let all g = List.length (List.filter (fun n -> n mod k = g) (List.init n Fun.id)) in
              check "how many of each" (found = List.init k (fun g -> Bson.doc [ ("_id", Bson.int g); ("n", Bson.int (all g)) ]));
              check_asked "by several" ~size ~few:0 ~more:600 ~wanted:(Fun.const true) (file ()) asked)))

let%test_unit "nobody looks often for what is in memory" =
  with_store (fun store _ ->
      let small = table store "small" 60 (Array.init 60_000 Fun.id) and large = table store "large" 6_000 (Array.init 2_000 Fun.id) in
      Store.read store (fun txn ->
          let look t = let found, asked, looks = with_disk Busy (fun () -> List.length (through txn t Store.everything)) in check "nothing is asked for" (asked = [||]); (found, looks) in
          let _, looks = look small in
          check (Printf.sprintf "%d looks at a thousand leaves" looks) (looks <= 100);
          let found, looks = look large in
          check (Printf.sprintf "%d looks at %d documents" looks found) (looks <= found / 2)))

module Model = Map.Make (String)

(* The disk is another one at each step, and some of what is read a transaction has only just written. *)
let%test_unit "whatever the disk does, it is the same that is found" =
  Random.init 7;
  with_store (fun store _ ->
      let t = write store (fun txn -> Store.db txn "t") and model = ref Model.empty in
      let one () = key (Random.int 20_000) in
      let some () = if Random.int 10 = 0 then String.make (2_000 + Random.int 20_000) 'l' else String.make (Random.int 200) 's' in
      let change txn =
        for _ = 1 to Random.int 3_000 do
          let k = one () in
          if Random.int 4 = 0 then begin ignore (Store.del txn t k); model := Model.remove k !model end
          else begin let v = some () in Store.put txn t k v; model := Model.add k v !model end
        done
      in
      let look txn =
        Recorder.reading (Recorder.pick [ Recorder.Quick; Busy; Far ]);
        let a = one () and b = one () and rev = Random.bool () in
        let lo, hi = if a < b then (a, b) else (b, a) in
        let there = List.filter (fun (k, _) -> k >= lo && k < hi) (Model.bindings !model) in
        let expected = if rev then List.rev there else there and range : Store.range = { lo; hi = Some hi } in
        check "the range" (expected = through txn t ~rev range);
        check "and in small steps" (expected = List.of_seq (Store.entries_of txn t ~rev range));
        let k = one () in
        check "one of them" (Model.find_opt k !model = Store.get txn t k);
        Recorder.reading Quick
      in
      for _ = 1 to 25 do
        write store (fun txn -> change txn; look txn; change txn; look txn);
        Store.read store (fun txn -> for _ = 1 to 6 do look txn done)
      done)

let () = exit (run ())
