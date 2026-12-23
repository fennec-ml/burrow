(* An index finds what a look at every document finds, with the same scores, however its documents came and went. *)
open Burrow_core
open Burrow_text
open Hunt_unit
module Map = Map.Make (String)

let table () =
  let all = ref Map.empty in
  { Table.find = (fun key -> Map.find_opt key !all);
    from = (fun key -> Map.to_seq_from key !all);
    put = (fun key value -> all := Map.add key value !all);
    remove = (fun key -> all := Map.remove key !all) }

let pick l = List.nth l (Random.int (List.length l))
let words = "house houses housing Häuser Haus krankenhaus cat cats concatenate the The with don't can't tea Tea TÉA tee teapot run running Runs ab^cd a`b \u{feff}bom x\u{feff}y Iİ ıi 42 _ é"

let text () =
  let word () = pick (String.split_on_char ' ' words) in
  String.concat "" (List.init (Random.int 9) (fun _ -> word () ^ pick [ " "; " "; " "; ", "; "-"; "\"" ]))

let languages = [ "english"; "german"; "turkish"; "none" ]

let document id : Bson.t =
  let field name = if Random.int 3 = 0 then [] else [ (name, if Random.int 4 = 0 then Bson.Array [ String (text ()); String (text ()) ] else String (text ())) ] in
  let language = if Random.int 6 = 0 then [ ("language", Bson.String (pick languages)) ] else [] in
  Document ((("_id", Bson.String id) :: language) @ field "a" @ field "b" @ field "c")

let phrase () =
  let text = String.map (function '"' -> ' ' | c -> c) (text ()) in
  let from = Random.int (String.length text + 1) in
  "\"" ^ String.sub text from (Random.int (Int.min 12 (String.length text - from) + 1)) ^ "\""

let search () =
  let part () = pick [ ""; ""; ""; ""; "-" ] ^ if Random.int 3 = 0 then phrase () else pick (String.split_on_char ' ' words) in
  String.concat " " (List.init (1 + Random.int 3) (fun _ -> part ()))

let fields languages =
  Fields.make ~weights:(pick [ [ ("a", 1.) ]; [ ("a", 3.); ("b", 1.) ]; [ ("$**", 1.); ("c", 10.) ] ]) ~language:(Option.get (Language.of_name (pick languages))) ~override:"language"

let check fields table living prefix =
  let text = search () in
  let count () = Random.int 6 = 0 in
  let search = Search.make ~case:(count ()) ~diacritics:(count ()) ~language:(Option.get (Language.of_name (pick languages))) text in
  let query = { Finding.fields; search; prefix; document = (fun id -> Option.map snd (Map.find_opt id living)) } in
  let expected =
    List.filter_map
      (fun (id, (p, doc)) -> if p = prefix then Option.map (fun score -> (id, score)) (One.score fields search doc) else None)
      (Map.bindings living)
  in
  let show l = String.concat ", " (List.map (fun (id, score) -> Printf.sprintf "%s: %h" id score) l) in
  let is what l = check_eq (Printf.sprintf "%S: %s" text what) ~show ~expected ~got:(List.sort compare l) in
  let found = List.of_seq (Seq.map (fun { Finding.id; score } -> (id, score)) (Finding.all table query ~scored:true)) in
  let best = List.of_seq (Seq.map (fun { Finding.id; score } -> (id, score)) (Finding.best table query)) in
  is "all" found;
  is "the best first" best;
  let falling = List.sort (fun (_, a) (_, b) -> Float.compare b a) best in
  check "in order" (List.map snd falling = List.map snd best);
  check_eq "how many" ~expected:(List.length expected) ~got:(Finding.count table query)

let%test_unit "documents come, change and go" =
  for seed = 1 to 12 do
    Random.init seed;
    let table = table () and fields = fields languages and living = ref Map.empty and next = ref 0 in
    let prefixes = pick [ [ "" ]; [ "x"; "y" ] ] in
    let add documents = Index.add fields table (List.map (fun (id, (prefix, value)) -> { Index.id; prefix; value }) documents) in
    for _ = 1 to 40 do
      (match Random.int 5 with
       | 0 | 1 ->
           let documents = List.init (pick [ 1; 1; 1; 2; 20; 300 ]) (fun _ -> incr next; let id = string_of_int !next in (id, (pick prefixes, document id))) in
           add documents;
           List.iter (fun (id, d) -> living := Map.add id d !living) documents
       | 2 ->
           let gone = List.filter (fun _ -> Random.int 3 = 0) (Map.bindings !living) in
           List.iter (fun (id, _) -> Index.remove table id; living := Map.remove id !living) gone
       | 3 when not (Map.is_empty !living) ->
           let id, _ = pick (Map.bindings !living) in
           let after = (pick prefixes, document id) in
           Index.remove table id;
           add [ (id, after) ];
           living := Map.add id after !living
       | _ -> if Random.int 4 = 0 then ignore (Index.tidy table));
      for _ = 1 to 5 do check fields table !living (pick prefixes) done
    done;
    while not (Index.tidy table) do () done;
    for _ = 1 to 20 do check fields table !living (pick prefixes) done
  done

let () = exit (run ())
