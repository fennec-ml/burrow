(* An index of columns says of each document what the document says, whatever was written, in which order, and how much of it is packed by now. *)
open Support
module Keys = Map.Make (String)

let pick = Random_bson.pick
let paths = [| "a"; "b"; "c"; "x.y"; "x"; "nobody has it"; "d"; "e"; "f"; "g" |]
let blocks () = Blocks.make (Array.map Query.Path.parse paths)

(* ---- documents ------------------------------------------------------------------------------------------------- *)

(* Values that take so many bits, whole numbers in doubles and such with something behind the point, a few different ones or many: all take turns. *)
let turn = ref 0

let column () : int -> Bson.t option =
  incr turn;
  let least = pick [ 0; -5; 1_000_000_000_000; -1_000_000_000_000 ] and width = List.nth [ 200; 60_000; 4_000_000_000; 1 lsl 52 ] (!turn / 9 mod 4) in
  let whole () = least + Random.full_int width and zero = pick [ None; Some (-0.) ] in
  let some = Array.init (pick [ 1; 2; 3; 9; 40; 200 ]) (fun _ -> Random_rows.value (Random.int Random_rows.kinds)) in
  let one =
    match !turn mod 9 with
    | 0 -> fun _ -> Bson.Int64 (Int64.of_int (whole ()))
    | 1 -> fun _ -> Date (Int64.of_int (whole ()))
    | 2 -> fun _ -> Float (match zero with Some zero when Random.int 200 = 0 -> zero | _ -> float_of_int (whole ()))
    | 3 -> fun _ -> if Random.int 3 = 0 then Int (Random.int 100) else Float (float_of_int (whole ()))
    | 4 -> fun _ -> Float (Random.float 1000.)
    | 5 -> fun _ -> Int (Random.int (pick [ 10; 1000; 1_000_000; 0x3fffffff ]))
    | 6 -> fun n -> String (Printf.sprintf "text %d" n)
    | 7 -> fun _ -> Int64 (pick [ Int64.min_int; Int64.max_int; Int64.of_int (Random.bits ()) ])
    | _ -> fun _ -> some.(Random.int (Array.length some))
  in
  let missing = pick [ 0; 0; 0; 20; 2 ] and others = pick [ 0; 0; 30; 7; 3 ] in
  fun n ->
    if missing > 0 && Random.int missing = 0 then None else Some (if others > 0 && Random.int others = 0 then Random_bson.value 1 else one n)

(* one after the other, and after some hundred they can be something else *)
let documents () =
  let columns = ref [] and n = ref 0 and odd_ones = Random.int 4 > 0 in
  fun () ->
    if !n mod 700 = 0 then columns := List.map (fun name -> (name, column ())) [ "a"; "b"; "c"; "d"; "e"; "f"; "g"; "y" ];
    incr n;
    let below v = let doc = d [ ("y", v) ] in if Random.int 50 = 0 then Bson.array [ doc ] else doc in
    let field (name, column) = Option.map (fun v -> if name = "y" then ("x", below v) else (name, v)) (column !n) in
    match Random.int 60 with
    | 0 when odd_ones -> Codec.encode (Random_bson.document 2)
    | 1 when odd_ones -> Codec.encode (d [ ("a", Bson.str (String.make (900 + Random.int 200) 'l')) ])
    | _ -> Codec.encode (d (List.filter_map field !columns))

(* Their keys are of one length, or not, and some of them the beginning of others. *)
let keys () : int -> string =
  let many = pick [ 10; 2000; 30_000 ] in
  match Random.int 6 with
  | 0 -> fun n -> Printf.sprintf "k%08d" n
  | 1 -> fun _ -> Printf.sprintf "%06d" (Random.int many)
  | 2 -> fun _ -> string_of_int (Random.int many)
  | 3 -> fun _ -> let n = Random.int many in String.make (n mod 40) 'k' ^ string_of_int n
  | 4 -> fun _ -> String.make (1 + Random.int (Int.min many 480)) 'k'
  | _ -> fun _ -> let n = Random.int many in Printf.sprintf "%05d%s" n (if n mod 7 = 0 then String.make 495 '\255' else String.make (n mod 3) '\000')

(* ---- what is written ----------------------------------------------------------------------------------------------- *)

let records_of txn index lo hi =
  let all = { (records index [ { lo; hi = Some hi } ]) with certain = true } in
  let scan = Scan.open_ txn ~records:index (how Never) ~at_once:64 [ all ] in
  let rec go found = if Scan.at_end scan then List.concat found else go (Scan.next scan None ~most:max_int :: found) in
  let found = go [] in
  Scan.close scan;
  found

(* A note says of each field that is there its number, in two bytes, the type and the value. That of a value that is not kept has none. *)
let asking raws =
  let of_field path =
    let t = Blocks.make [| Query.Path.parse path |] in
    let asks raw = let note = Blocks.note_of t raw in String.length note = 4 && note.[3] = '\xa2' in
    List.length (List.filter asks raws)
  in
  List.map of_field (Array.to_list paths)

let right what t txn index table =
  let rec go from (sum : Blocks.findings) =
    let f = Blocks.check t txn index ~documents:table from in
    let first = if sum.first = "" then f.first else sum.first in
    let sum = { f with missing = sum.missing + f.missing; extra = sum.extra + f.extra; wrong = sum.wrong + f.wrong; notes = sum.notes + f.notes; first } in
    if f.over then sum else go (Blocks.last t) sum
  in
  let f = go "" { missing = 0; extra = 0; wrong = 0; notes = 0; first = ""; over = false } in
  let faults = Printf.sprintf "%s: %d are missing, %d too many, %d wrong, the first is %S" what f.missing f.extra f.wrong f.first in
  check faults (f.missing + f.extra + f.wrong = 0);
  let behind n raw = let key = Raw.key raw in String.sub key n (String.length key - n) in
  let blocks = List.map (behind 1) (records_of txn index "b" "c") and columns = List.map (behind 3) (records_of txn index "c" "d") in
  check (what ^ ": no column is left of a block that is gone") (List.for_all (fun key -> List.mem key blocks) (List.sort_uniq compare columns));
  let notes = List.length (records_of txn index "n" "o") in
  check_eq ~show:string_of_int "so many notes" ~expected:notes ~got:(Blocks.notes txn index);
  check_eq ~show:string_of_int "and all of them were read" ~expected:notes ~got:f.notes;
  if notes = 0 then check_eq ~show:(fun all -> String.concat " " (List.map string_of_int all)) (what ^ ": so many rows of each field are asked of the documents")
      ~expected:(asking (records_of txn table "" "\255\255")) ~got:(Array.to_list (Blocks.asking txn index ~fields:(Array.length paths)))

let let_pack t txn index ~most = while Blocks.pack t txn index ~most do () done

(* The form of each column and the bits of its numbers, as the file has them. *)
let forms txn index seen =
  let one raw = let s = Raw.document raw in Hashtbl.replace seen (Char.code s.[4], Char.code s.[6], Char.code s.[7]) () in
  List.iter one (records_of txn index "c" "d")

let%test_unit "random documents come, change and go" =
  Random.init 41;
  let seen = Hashtbl.create 100 and most_there = ref 0 in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) in
      for round = 1 to 150 do
        L.clear txn table;
        L.clear txn index;
        let t = blocks () and there = ref Keys.empty and key = keys () and document = documents () and written = ref 0 in
        let note key document = L.put txn index (Blocks.noted key) document in
        let write () =
          incr written;
          let key = key !written and doc = document () in
          there := Keys.add key () !there;
          L.put txn table key doc;
          note key (Blocks.note t doc)
        in
        let delete key = there := Keys.remove key !there; ignore (L.del txn table key); note key Blocks.gone in
        for step = 1 to 1 + Random.int 8 do
          for _ = 1 to pick [ 1; 30; 700; 3000 ] do write () done;
          (match Random.int 4 with
           | 0 -> Keys.iter (fun key () -> if Random.int 3 = 0 then delete key) !there
           (* all from here to there, so that a block has only few left or none *)
           | 1 ->
             let a = key (Random.int (!written + 1)) and b = key (Random.int (!written + 1)) in
             Keys.iter (fun key () -> if key >= a && key < b then delete key) !there
           | _ -> ());
          delete (key 0);
          let most = pick [ 0; 10; 500; 5000 ] in
          let_pack t txn index ~most;
          check "no more than so many are left" (Blocks.notes txn index <= most);
          most_there := Int.max !most_there (Keys.cardinal !there);
          right (Printf.sprintf "step %d of round %d, %d documents" step round (Keys.cardinal !there)) t txn index table
        done;
        forms txn index seen
      done);
  check (Printf.sprintf "%d documents at most" !most_there) (!most_there > 5000);
  let has form bits = Hashtbl.fold (fun (f, b, _) () found -> found || (f = form && b = bits)) seen false in
  let with_ form what = Hashtbl.fold (fun (f, _, w) () found -> found || (f = form && w land what > 0)) seen false in
  let same = 0 and slots = 1 and codes = 2 and doubles = 3 and longs = 4 in
  List.iter
    (fun (form, bits) -> List.iter (fun bits -> check (Printf.sprintf "form %d with %d bits was there" form bits) (has form bits)) bits)
    [ (same, [ 0 ]); (slots, [ 0 ]); (codes, [ 1; 2; 4; 8 ]); (doubles, [ 8; 16; 32; 64 ]); (longs, [ 8; 16; 32; 64 ]) ];
  check "doubles with int32 among them, and with others" (with_ doubles 1 && with_ doubles 2 && with_ longs 2)

let%test_unit "made of the documents that are there, while others write" =
  Random.init 42;
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) in
      for round = 1 to 20 do
        L.clear txn table;
        L.clear txn index;
        let t = blocks () and other = blocks () and key = keys () and document = documents () in
        let written = ref 0 in
        let write () =
          incr written;
          let key = key !written in
          if Random.int 5 = 0 then ignore (L.del txn table key) else L.put txn table key (document ());
          key
        in
        for _ = 1 to pick [ 0; 1; 960; 961; 9000 ] do ignore (write ()) done;
        let rec fill from =
          let over = Blocks.gather t txn ~documents:table from and last = Blocks.last t in
          let meanwhile () =
            let key = write () in
            let doc = L.get txn table key in
            L.put txn index (Blocks.noted key) (Option.fold ~none:Blocks.gone ~some:(Blocks.note other) doc)
          in
          for _ = 1 to Random.int 200 do meanwhile () done;
          check "nobody else has put any" (Blocks.put t txn index);
          if not over then fill (last ^ "\000")
        in
        fill "";
        right (Printf.sprintf "round %d" round) t txn index table;
        let_pack other txn index ~most:0;
        right (Printf.sprintf "round %d, packed" round) t txn index table
      done)

let%test_unit "only the first to come puts down blocks" =
  Random.init 43;
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) in
      let one = blocks () and other = blocks () and document = documents () in
      let from t = if Blocks.last t = "" then "" else Blocks.last t ^ "\000" in
      let put t = ignore (Blocks.gather t txn ~documents:table (from t)); Blocks.put t txn index in
      for n = 0 to 8999 do L.put txn table (key n) (document ()) done;
      let note t n = L.put txn index (Blocks.noted (key n)) (Blocks.note t (Option.get (L.get txn table (key n)))) in
      note other 8000;
      ignore (Blocks.gather one txn ~documents:table "");
      Blocks.asking txn index ~fields:(Array.length paths) |> Array.iter (fun n -> check "nothing is written before it is put" (n = 0));
      check "a note does not matter, nor that it has gathered before" (ignore (Blocks.gather one txn ~documents:table ""); Blocks.put one txn index);
      check "another one comes too late" (not (put other));
      check "also with others" (not (put other));
      check "and the first one goes on" (put one);
      for n = 0 to 8999 do note other n done;
      right "each document can be noted all the same" one txn index table;
      let_pack other txn index ~most:0;
      right "and packed" one txn index table)

let%test_unit "some come in front of a block, and it is parted" =
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) and t = blocks () in
      let write n =
        let doc = Codec.encode (d [ ("a", Bson.Int (n mod 5)); ("b", String "b") ]) in
        L.put txn table (key n) doc;
        L.put txn index (Blocks.noted (key n)) (Blocks.note t doc)
      in
      for n = 1000 to 1959 do write n done;
      let_pack t txn index ~most:0;
      check "it is one" (List.length (records_of txn index "b" "c") = 1);
      for n = 0 to 199 do write n done;
      let_pack t txn index ~most:0;
      check "they are two" (List.length (records_of txn index "b" "c") = 2);
      right "of which one has all that came" t txn index table)

let%test_unit "what is wrong is found" =
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) in
      let doc n = Codec.encode (d [ ("a", Bson.Int n); ("b", String "b") ]) and t = blocks () in
      for n = 0 to 2999 do L.put txn table (key n) (doc n) done;
      while not (Blocks.gather t txn ~documents:table (if Blocks.last t = "" then "" else Blocks.last t ^ "\000")) do ignore (Blocks.put t txn index) done;
      ignore (Blocks.put t txn index);
      right "nothing is" t txn index table;
      let found () =
        let rec go from (missing, extra, wrong, first) =
          let f = Blocks.check t txn index ~documents:table from in
          let all = (missing + f.missing, extra + f.extra, wrong + f.wrong, if first = "" then f.first else first) in
          if f.over then all else go (Blocks.last t) all
        in
        go "" (0, 0, 0, "")
      in
      let show (a, b, c, first) = Printf.sprintf "%d missing, %d too many, %d wrong, first %s" a b c first in
      let finds what expected f = f (); check_eq ~show what ~expected ~got:(found ()) in
      finds "a document that nobody has noted" (1, 0, 0, key 1500 ^ "x") (fun () -> L.put txn table (key 1500 ^ "x") (doc 0));
      finds "and one that has gone" (1, 1, 0, key 7) (fun () -> ignore (L.del txn table (key 7)));
      finds "and one that is another" (1, 1, 1, key 5) (fun () -> L.put txn table (key 5) (doc 6));
      finds "and one behind the last" (2, 1, 1, key 5) (fun () -> L.put txn table (key 5000) (doc 6)))

(* The file can have anything. Nobody reads beyond a record then, and what cannot be is told. *)
let%test_unit "a broken one is told, or it is another one" =
  Random.init 44;
  let told = ref 0 and rounds = 400 in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) and t = blocks () and document = documents () in
      let write n = let doc = document () in L.put txn table (key n) doc; L.put txn index (Blocks.noted (key n)) (Blocks.note t doc) in
      List.iter write (List.init 2500 Fun.id);
      let_pack t txn index ~most:0;
      List.iter write (List.init 60 (fun n -> 50 * n));
      let all = List.map (fun raw -> (Raw.key raw, Raw.document raw)) (records_of txn index "a" "o") in
      let by_a = Option.get (snd (Test_calculate.compiled [ d [ ("$group", d [ ("_id", Bson.str "$a"); ("sum", d [ ("$sum", Bson.str "$x.y") ]) ]) ] ])) in
      let asked = of_group by_a in
      let numbers = Blocks.numbers (Array.map Query.Path.parse paths) asked.fields in
      let look_at_all () = let rec go from = let f = Blocks.check t txn index ~documents:table from in if not f.over then go (Blocks.last t) in go "" in
      let calculate () = ignore (Test_calculate.calculated (fun t -> ignore (Calculate.columns t txn ~index ~documents:table numbers)) asked) in
      let count () = ignore (Blocks.asking txn index ~fields:(Array.length paths)) in
      for _ = 1 to rounds do
        L.clear txn index;
        List.iter (fun (key, record) -> L.put txn index key record) all;
        let key, record = pick all in
        let size = String.length record in
        let broken = Bytes.of_string (if Random.int 4 = 0 then String.sub record 0 (Random.int (size + 1)) else record) in
        let size = Bytes.length broken in
        if size > 0 then
          for _ = 1 to Random.int 4 do Bytes.set_uint8 broken (Random.int (if Random.bool () then Int.min 40 size else size)) (Random.int 256) done;
        L.put txn index key (Bytes.to_string broken);
        (* what is wrong inside of a value is told by whoever reads that, as in a document *)
        let tell f = match f () with () -> () | exception (L.Damaged | Codec.Malformed _) -> incr told in
        List.iter tell [ look_at_all; calculate; count; (fun () -> let_pack t txn index ~most:0) ]
      done);
  check (Printf.sprintf "%d were told" !told) (!told > rounds / 2)

(* Of each only one place is wrong, and only one look sees it. *)
let%test_unit "whatever cannot be in a record is told" =
  let compiled group = of_group (Option.get (snd (Test_calculate.compiled [ d [ ("$group", d (("_id", Bson.Null) :: group)) ] ]))) in
  let count = compiled [ ("n", d [ ("$sum", Bson.int 1) ]) ] and sum = compiled [ ("n", d [ ("$sum", Bson.str "$a") ]) ] in
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) and t = blocks () in
      let calculated (asked : Query.Calculation.t) =
        let numbers = Blocks.numbers (Array.map Query.Path.parse paths) asked.fields in
        ignore (Test_calculate.calculated (fun t -> ignore (Calculate.columns t txn ~index ~documents:table numbers)) asked)
      in
      let all () = ignore (Blocks.check t txn index ~documents:table ""); calculated count; calculated sum in
      let broken what ?(key = key) ?(n = 100) ?(read = all) value record change =
        let write n =
          let doc = Codec.encode (d [ ("a", value n) ]) in
          L.put txn table (key n) doc;
          L.put txn index (Blocks.noted (key n)) (Blocks.note t doc)
        in
        L.clear txn table;
        L.clear txn index;
        List.iter write (List.init n Fun.id);
        let_pack t txn index ~most:0;
        read ();
        L.put txn index record (change (Option.get (L.get txn index record)));
        check what (match read () with () -> false | exception L.Damaged -> true)
      in
      let byte at change s = String.mapi (fun n c -> if n = at then Char.chr (change (Char.code c) land 255) else c) s in
      let without size s = String.sub s 0 (String.length s - size) and column = "c\000\000" in
      let number n = Bson.Int n and fraction n = Bson.Float (float_of_int n +. 0.5) and few n = Bson.Int (n mod 3) in
      broken "a key that is cut" number "b" (without 1);
      broken "a key that goes on behind the record" ~key:string_of_int number "b" (byte (8 + (4 * 99)) succ);
      broken "one that ends before it begins" ~key:(Printf.sprintf "prefix%d") number "b" (byte (8 + 6 + (4 * 5)) (Fun.const 7));
      broken "no documents" number "b" (byte 0 (Fun.const 0));
      broken "more documents than there can be" ~read:(fun () -> calculated count) number "b" (fun s -> byte 1 (Fun.const 5) s ^ String.make (2 * 5 * 256) '9');
      broken "more values than documents" number column (byte 0 succ);
      broken "numbers that are cut" fraction column (without 8);
      broken "numbers of no size" number column (byte 6 (Fun.const 4));
      broken "no such form" number column (byte 4 (Fun.const 9));
      broken "a code that has no value" few column (byte 16 (Fun.const 255));
      broken "a value that is cut" few column (without 1);
      broken "a value of no document" ~n:10 (fun n -> if n = 4 then Bson.str "text" else number n) column (fun s -> byte (32 + 6) (( + ) 4) s ^ "\x10abcd");
      let count () = ignore (Blocks.asking txn index ~fields:(Array.length paths)) in
      broken "more rows of a field than there can be" ~read:count number "a" (byte (24 + 2) (Fun.const 9));
      broken "another number of fields" ~read:count number "a" (byte 16 succ);
      broken "fields that are cut" ~read:count number "a" (without 8))

let%test_unit "nothing is noted twice, and what is not kept is asked of the document" =
  let t = Blocks.make (Array.map Query.Path.parse [| "a"; "x.y" |]) in
  let note doc = Blocks.note t (Codec.encode (d doc)) in
  let a = ("a", Bson.Int 1) and x v = ("x", v) and y v = d [ ("y", v) ] in
  check "of other fields nothing is said" (note [ a; ("b", Bson.Int 1) ] = note [ ("b", Bson.Int 2); a ]);
  check "but of these" (note [ a ] <> note [ ("a", Bson.Int 2) ] && note [ a ] <> note [ ("a", Bson.Float 1.) ]);
  let long n = Bson.str (String.make n 'l') in
  check "long texts are all the same" (note [ ("a", long 1001) ] = note [ ("a", long 5000) ] && note [ ("a", long 900) ] <> note [ ("a", long 901) ]);
  check "and those with an array on the way" (note [ x (Bson.array [ y (Bson.Int 1) ]) ] = note [ x (Bson.array [ y (Bson.Int 2) ]) ]);
  check "one that has nothing is still there" (note [] <> Blocks.gone)

(* ---- what is calculated with it -------------------------------------------------------------------------------------------------- *)

(* With so many documents looked up. *)
let count_in_it txn index table paths (asked : Query.Calculation.t) t =
  Calculate.columns t txn ~index ~documents:table (Blocks.numbers paths asked.fields)

(* Documents of three kinds, and what is asked of them. *)
let kinds =
  [ (fun docs -> Random_rows.(documents docs, "x" :: "no" :: fields, fun docs -> (group (), selector docs, pick fields)));
    (fun docs ->
      let names = "a.b" :: "b.k" :: List.filter (( <> ) "") Random_bson.names in
      (* an expression finds an array where there is one on the way, which only the document can say *)
      let computed () = d [ ("$expr", d [ (pick [ "$gt"; "$eq"; "$lte"; "$ne" ], Bson.array [ Bson.str ("$" ^ pick names); d [ ("$literal", Random_bson.value 1) ] ]) ]) ] in
      let ask _ = (Test_calculate.random_group (), (if Random.int 3 = 0 then computed () else Random_bson.selector 2), pick names) in
      (List.init docs (fun _ -> Random_bson.document 2), names, ask));
    (fun docs ->
      let names = [ "n"; "m"; "k"; "f"; "s"; "w"; "v"; "l"; "o.p"; "o"; "items"; "items.p" ] in
      let compared () = d [ (pick names, d [ (pick [ "$gt"; "$lte"; "$ne" ], Random_expressions.(of_kind (pick kinds))) ]) ] in
      let selector () = if Random.bool () then compared () else Random_expressions.selector [] 2 in
      (Random_expressions.documents docs, names, fun _ -> (Random_expressions.group (), selector (), pick names))) ]

let%test_unit "a calculation finds in it what it finds in the documents" =
  Random.init 43;
  let some_names all = List.filter (fun _ -> Random.int 4 > 0) (List.map snd (List.sort compare (List.map (fun name -> (Random.bits (), name)) all))) in
  let groups = ref 0 and failed = ref 0 in
  Test_calculate.odd := 0;
  with_table (fun txn table ->
      let index = Option.get (L.dbi_open txn "columns" ~create:true) in
      for round = 1 to 48 do
        L.clear txn table;
        L.clear txn index;
        let docs, names, ask = (List.nth kinds (round mod 3)) (pick [ 1; 40; 900; 3000 ]) in
        let names = if round mod 10 = 0 then [] else some_names names and all = Array.of_list docs in
        let paths = Array.of_list (List.map (fun name -> Query.Path.(unnumbered (parse name))) names) in
        let t = Blocks.make paths in
        let in_it asked t = ignore (count_in_it txn index table paths asked t) in
        let put n doc = let doc = Codec.encode doc in L.put txn table (key n) doc; L.put txn index (Blocks.noted (key n)) (Blocks.note t doc) in
        Array.iteri put all;
        let_pack t txn index ~most:(pick [ 0; 0; 100 ]);
        (* and then some come, change and go *)
        for _ = 1 to pick [ 0; 0; 5; 500 ] do
          let n = Random.int (Array.length all + 9) in
          if Random.int 3 > 0 then put n (pick docs) else begin ignore (L.del txn table (key n)); L.put txn index (Blocks.noted (key n)) Blocks.gone end
        done;
        for _ = 1 to 25 do
          let vars = vars (pick (None :: None :: None :: collations)) in
          let collation = vars.collation in
          let stage, selector, path = ask docs in
          let m = if Random.bool () then None else match Query.Matcher.compile ~vars selector with m -> Some m | exception Query.Refused.Refused _ -> None in
          let test = Option.map Raw.test m and matches (raw : Raw.t) = raw.sure || Query.Matcher.matches (Option.get m) (Raw.decode raw) in
          let what = String.concat " " [ String.concat "," names; (if m = None then "" else show selector); show stage; path ] in
          let both asked compare =
            let run source = Test_calculate.(answer (fun () -> calculated ?collation ~matches source asked)) in
            match (run (Test_calculate.scanned txn table ?test), run (in_it asked)) with
            | Ok expected, Ok got -> groups := !groups + List.length got; compare expected got
            | Error expected, Error got -> incr failed; check_eq ~show:string_of_int what ~expected ~got
            | Ok _, Error code -> fail (Printf.sprintf "%s: it is refused with %d" what code)
            | Error code, Ok _ -> fail (Printf.sprintf "%s: it is not refused with %d" what code)
          in
          let in_order expected got = same what ~expected:(Array expected) ~got:(Array got) in
          (match Test_calculate.compiled ~vars [ stage ] with
           | exception Query.Refused.Refused _ -> ()
           | _, by -> Option.iter (fun by -> both (of_group ?collation ?test by) in_order) by);
          Option.iter (fun asked -> both asked in_order) (Query.Calculation.of_values ?collation ?test Query.Path.(unnumbered (parse path)));
          let count asked source = Test_calculate.(answer (fun () -> calculating ?collation ~matches source asked (fun t -> Calculate.arrived t))) in
          let show = function Ok n -> string_of_int n | Error code -> Printf.sprintf "refused with %d" code in
          Option.iter (fun test ->
              let asked = Query.Calculation.of_test ?collation test in
              check_eq ~show what ~expected:(count asked (Test_calculate.scanned txn table ~test)) ~got:(count asked (in_it asked)))
            test
        done
      done);
  let odd = !Test_calculate.odd in
  check (Printf.sprintf "%d groups, %d values that C does not know, %d that fail" !groups odd !failed) (!groups > 300_000 && odd > 30_000 && !failed > 100)

let%test_unit "nobody goes to a document whose values are all there" =
  with_table (fun txn table ->
      let paths = Array.map Query.Path.parse [| "a"; "b" |] in
      let index = Option.get (L.dbi_open txn "columns" ~create:true) and t = Blocks.make paths in
      let doc n = Codec.encode (d [ ("a", Bson.Int (n mod 7)); ("b", if n mod 10 = 0 then Bson.str (String.make 1001 'l') else Bson.Int n); ("c", Bson.Int 1) ]) in
      for n = 0 to 2999 do L.put txn index (Blocks.noted (key n)) (Blocks.note t (doc n)) done;
      let_pack t txn index ~most:300;
      let looked_up = ref 0 in
      let count ?of_what selector =
        let fold = ("n", d [ ("$sum", Option.value of_what ~default:(Bson.int 1)) ]) in
        let _, by = Test_calculate.compiled [ d [ ("$group", d [ ("_id", Bson.str "$a"); fold ]) ] ] in
        let m = Query.Matcher.compile (d selector) in
        let test = if selector = [] then None else Some (Raw.test m) and matches raw = Query.Matcher.matches m (Raw.decode raw) in
        let asked = of_group ?test (Option.get by) in
        List.length (Test_calculate.calculated ~matches (fun t -> looked_up := count_in_it txn index table paths asked t) asked)
      in
      let is_there f = match f () with _ -> true | exception L.Damaged -> false in
      check "there is no document at all" (count [] = 7 && !looked_up = 0);
      check "also if some are asked for by it" (count [ ("a", d [ ("$gt", Bson.Int 4) ]) ] = 2 && !looked_up = 0);
      check "and it is damaged if somebody asks for one" (not (is_there (fun () -> count [ ("b", Bson.Int 1) ])));
      check "also for another field" (not (is_there (fun () -> count ~of_what:(Bson.str "$c") [])));
      for n = 0 to 2999 do L.put txn table (key n) (doc n) done;
      let looks_up what expected ?of_what selector = ignore (count ?of_what selector); check_eq ~show:string_of_int what ~expected ~got:!looked_up in
      looks_up "those with a long text" 300 [ ("b", d [ ("$gt", Bson.Int 7) ]) ];
      looks_up "but only among those that count" (List.length (List.filter (fun n -> n mod 10 = 0 && n mod 7 = 5) (List.init 3000 Fun.id)))
        ~of_what:(Bson.str "$b") [ ("a", Bson.Int 5) ];
      looks_up "and all of a field that it does not have" 3000 ~of_what:(Bson.str "$c") [])
