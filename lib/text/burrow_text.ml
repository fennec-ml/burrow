open Query

let explained (search : Search.t) () =
  let strings l = Bson.Array (List.map Bson.str l) and phrases l = List.map (fun (phrase : Search.phrase) -> phrase.text) l in
  Bson.doc
    [ ("terms", strings (Term.Set.elements (Option.value ~default:search.terms search.exact)));
      ("negatedTerms", strings (Term.Set.elements search.not_terms));
      ("phrases", strings (phrases search.phrases));
      ("negatedPhrases", strings (phrases search.not_phrases)) ]

let in_full (fields : Fields.t) ({ search; language; case; diacritics } : Text_index.asked) =
  let language = Option.value ~default:fields.language.name language in
  Bson.doc [ ("$search", String search); ("$language", String language); ("$caseSensitive", Bool case); ("$diacriticSensitive", Bool diacritics) ]

let finding ?(every = false) (fields : Fields.t) search ~in_full : Text_index.search =
  let query prefix = { Finding.fields; search; prefix; every } in
  { words = Term.Set.cardinal search.terms;
    score = One.score fields search;
    count = (fun ~prefix lookup -> Finding.count (query prefix) lookup);
    all = (fun ~prefix ~scored -> Finding.all (query prefix) ~scored);
    best = (fun ~prefix ~enough -> Finding.best (query prefix) ~enough);
    in_full;
    explained = explained search }

let search (fields : Fields.t) ({ search; language; case; diacritics } as asked : Text_index.asked) =
  let known name =
    match Language.of_name name with Some language -> language | None -> Refused.refuse 2 "unsupported language: \"%s\" for text index version 3" name
  in
  finding fields (Search.make ~case ~diacritics ~language:(Option.fold ~none:fields.language ~some:known language) search) ~in_full:(in_full fields asked)

let everything (fields : Fields.t) () =
  let score doc = if One.terms fields doc = [] then None else Some 0. in
  { (finding fields ~every:true (Search.make ~language:fields.language "") ~in_full:Null) with score }

let make keys ~options : Text_index.t =
  let { Options.keys; ordinary; before; options; fields } = Options.read keys ~options in
  { keys;
    ordinary;
    before;
    options;
    reads = Fields.first_names fields;
    size = Fields.size fields;
    terms = (fun doc -> One.terms fields doc);
    same = Fields.same fields;
    number = Index.number;
    write = Index.write fields;
    gather = Index.gather fields;
    tidy = Index.tidy;
    inspect = Inspection.inspect fields;
    search = search fields;
    everything = everything fields;
    memory = Table.in_memory }

let install () = Text_index.library := Some make

module%fixture Map = Map.Make (String)

let%fixture pick l = List.nth l (Random.int (List.length l))

let%fixture words =
  "house houses housing Häuser Haus krankenhaus cat cats concatenate the The with don't can't tea Tea TÉA tee teapot run running Runs ab^cd a`b \u{feff}bom \
   x\u{feff}yz xyz Iİ ıi 42 _ é \u{301} ´ \u{feff} \u{301}\u{feff}"

let%fixture text () =
  let word () = pick (String.split_on_char ' ' words) in
  String.concat "" (List.init (Random.int 9) (fun _ -> word () ^ pick [ " "; " "; " "; ", "; "-"; "\"" ]))

let%fixture languages = [ "english"; "german"; "turkish"; "none" ]

let%fixture document id : Bson.t =
  let field name = if Random.int 3 = 0 then [] else [ (name, if Random.int 4 = 0 then Bson.Array [ String (text ()); String (text ()) ] else String (text ())) ] in
  let language = if Random.int 6 = 0 then [ ("language", Bson.String (pick languages)) ] else [] in
  Document ((("_id", Bson.String id) :: language) @ field "a" @ field "b" @ field "c")

let%fixture phrase () =
  let text = String.map (function '"' -> ' ' | c -> c) (text ()) in
  let from = Random.int (String.length text + 1) in
  "\"" ^ String.sub text from (Random.int (Int.min 12 (String.length text - from) + 1)) ^ "\""

let%fixture search_of_index () =
  let part () = pick [ ""; ""; ""; ""; "-" ] ^ if Random.int 3 = 0 then phrase () else pick (String.split_on_char ' ' words) in
  String.concat " " (List.init (1 + Random.int 3) (fun _ -> part ()))

(* ---- an index and what is in it --------------------------------------------------------------------------------- *)
type%fixture state = { index : Query.Text_index.t; mutable memory : Query.Text_index.memory; mutable living : (string * Bson.t) Map.t; mutable last : int }

let%fixture with_weights weights language =
  let options = [ ("weights", Bson.doc (List.map (fun (name, n) -> (name, Bson.int n)) weights)); ("default_language", Bson.str language) ] in
  let index = make [ ("_fts", Bson.str "text"); ("_ftsx", Bson.int 1) ] ~options in
  { index; memory = index.memory; living = Map.empty; last = 0 }

let%fixture state () = with_weights (pick [ [ ("a", 1) ]; [ ("a", 3); ("b", 1) ]; [ ("$**", 1); ("c", 10) ] ]) (pick languages)
let%fixture edit s f = s.memory <- s.memory.edited f

let%fixture write s ~gone ~come =
  edit s (fun table -> s.index.write table ~gone ~come:(List.map (fun (id, (prefix, value)) -> { Query.Text_index.id; prefix; value; size = 0 }) come));
  s.living <- List.fold_left (fun living id -> Map.remove id living) s.living gone;
  s.living <- List.fold_left (fun living (id, d) -> Map.add id d living) s.living come

let%fixture tidy s =
  let over = ref true in
  edit s (fun table -> over := s.index.tidy table ~all:true);
  !over

let%fixture lookup s search = Query.Text_index.lookup search s.memory.table (fun id -> Option.map snd (Map.find_opt id s.living))

let%fixture change s prefixes =
  let fresh () = s.last <- s.last + 1; string_of_int s.last in
  match Random.int 5 with
  | 0 | 1 -> write s ~gone:[] ~come:(List.init (pick [ 1; 1; 1; 2; 20; 300 ]) (fun _ -> let id = fresh () in (id, (pick prefixes, document id))))
  | 2 -> write s ~gone:(List.filter (fun _ -> Random.int 3 = 0) (List.map fst (Map.bindings s.living))) ~come:[]
  | 3 when not (Map.is_empty s.living) ->
    let id, _ = pick (Map.bindings s.living) in
    write s ~gone:[ id ] ~come:[ (id, (pick prefixes, document id)) ]
  | _ -> if Random.int 4 = 0 then ignore (tidy s)

(* ---- what is found in it ------------------------------------------------------------------------------------------- *)
let%fixture asked () =
  let count () = Bson.Bool (Random.int 6 = 0) in
  Bson.doc
    [ ("$search", Bson.str (search_of_index ())); ("$language", Bson.str (pick languages)); ("$caseSensitive", count ()); ("$diacriticSensitive", count ()) ]

let%fixture expected s (search : Query.Text_index.search) prefix =
  List.filter_map (fun (id, (p, doc)) -> if p = prefix then Option.map (fun score -> (id, score)) (search.score doc) else None) (Map.bindings s.living)

let%fixture show l = String.concat ", " (List.map (fun (id, score) -> Printf.sprintf "%s: %h" id score) l)

(* [lookups] gives one for each step *)
let%fixture rec found (reading : Query.Text_index.reading) lookups =
  match reading.next (lookups ()) with None -> [] | Some ({ id; score; _ }, rest) -> (id, score) :: found rest lookups

(* all of them, however few were said to be enough *)
let%fixture best (search : Query.Text_index.search) ~prefix = search.best ~prefix ~enough:(pick [ None; Some 1; Some 3; Some max_int ])

let%fixture compare_all s prefix =
  let asked = asked () in
  let search = s.index.search (Query.Text_index.asked asked) in
  let expected = expected s search prefix and one = lookup s search in
  let lookups = pick [ (fun () -> one); (fun () -> lookup s search) ] in
  let is what l = Hunt_unit.check_eq (Bson.to_string asked ^ ": " ^ what) ~show ~expected ~got:(List.sort compare l) in
  let best = found (best search ~prefix) lookups in
  is "all" (found (search.all ~prefix ~scored:true) lookups);
  is "the best first" best;
  Hunt_unit.check "in order" (List.sort (fun a b -> Float.compare b a) (List.map snd best) = List.map snd best);
  Hunt_unit.check_eq "how many" ~expected:(List.length expected) ~got:(search.count ~prefix one);
  let every = s.index.everything () in
  let there = List.filter_map (fun (id, (_, doc)) -> Option.map (fun score -> (id, score)) (every.score doc)) (Map.bindings s.living) in
  Hunt_unit.check_eq "all that have a word" ~show ~expected:there ~got:(List.sort compare (found (every.all ~prefix:"" ~scored:false) lookups));
  Hunt_unit.check_eq "how many have one" ~expected:(List.length there) ~got:(every.count ~prefix:"" one)

let%test_unit "documents come, change and go [budget 7000ms: 1,500 searches by chance, each against every document]" =
  for seed = 1 to 6 do
    Random.init seed;
    let s = state () and prefixes = pick [ [ "" ]; [ "x"; "y" ] ] in
    for _ = 1 to 40 do
      change s prefixes;
      for _ = 1 to 5 do compare_all s (pick prefixes) done
    done;
    while not (tidy s) do () done;
    for _ = 1 to 20 do compare_all s (pick prefixes) done
  done

let%test_unit "others write while somebody reads [budget 400ms: 20 indexes by chance]" =
  for seed = 1 to 20 do
    Random.init seed;
    let s = state () in
    for _ = 1 to 5 do change s [ "" ] done;
    let search = s.index.search (Query.Text_index.asked (asked ())) in
    let before = expected s search "" and was = s.living in
    let has_begun = ref false in
    let lookups () = if !has_begun && Random.int 10 = 0 then change s [ "" ]; has_begun := true; lookup s search in
    let found = found (pick [ best search ~prefix:""; search.all ~prefix:"" ~scored:true ]) lookups in
    let stays (id, _) = match (Map.find_opt id was, Map.find_opt id s.living) with Some a, Some b -> a == b | _ -> false in
    let sorted l = List.sort compare l in
    Hunt_unit.check_eq "what nobody has changed is found" ~show ~expected:(sorted (List.filter stays before)) ~got:(sorted (List.filter stays found));
    Hunt_unit.check "nothing twice, and nothing else" (List.for_all (fun f -> List.mem f before) found && List.length (List.sort_uniq compare found) = List.length found)
  done

(* how many terms each document has in it, and how many documents it has besides *)
let%fixture inspected s =
  let there = s.index.inspect s.memory.table in
  let terms = List.map (fun (id, (prefix, value)) -> there.terms { Query.Text_index.id; prefix; value; size = 0 }) (Map.bindings s.living) in
  (terms, there.others ())

let%test_unit "it is right until something of it is lost [budget 400ms: 60 indexes by chance]" =
  for seed = 1 to 60 do
    Random.init seed;
    let s = state () in
    for _ = 1 to 8 do change s [ "x"; "y" ] done;
    write s ~gone:[] ~come:[ ("one more", ("x", Bson.doc [ ("a", Bson.str "house") ])) ];
    let right = (List.map (fun (_, (_, doc)) -> Some (List.length (s.index.terms doc))) (Map.bindings s.living), 0) in
    Hunt_unit.check "right" (inspected s = right);
    let key, _ = pick (List.of_seq (s.memory.table.from "")) in
    edit s (fun table -> table.remove key);
    Hunt_unit.check (Printf.sprintf "seed %d: not without %S" seed key) (inspected s <> right)
  done

(* what a disk can make of an entry *)
let%fixture damaged text =
  let n = String.length text in
  let at = Random.int (n + 1) in
  match Random.int 5 with
  | 0 -> String.sub text 0 at
  | 1 -> String.sub text at (n - at)
  | 2 -> String.sub text 0 at ^ String.init (Random.int 9) (fun _ -> Char.chr (Random.int 256)) ^ String.sub text at (n - at)
  | _ ->
    let bytes = Bytes.of_string text in
    for _ = 0 to Random.int 4 do if n > 0 then Bytes.set bytes (Random.int n) (pick [ '\000'; '\001'; '\127'; '\128'; '\255'; Char.chr (Random.int 256) ]) done;
    Bytes.to_string bytes

let%test_unit "whatever becomes of it, there is an answer or an error, and an end [budget 1500ms: 100 damaged indexes]" =
  let damages = ref 0 in
  let attempt f = match f () with _ -> () | exception (Codec.Malformed _ | Query.Refused.Refused _) -> incr damages in
  for seed = 1 to 100 do
    Random.init seed;
    let s = state () in
    for _ = 1 to 1 + Random.int 12 do change s [ "x"; "y" ] done;
    for _ = 0 to Random.int 2 do
      let key, text = pick (("", "") :: List.of_seq (s.memory.table.from "")) in
      if key <> "" then edit s (fun table -> if Random.int 4 = 0 then table.put (damaged key) text else table.put key (damaged text))
    done;
    attempt (fun () -> inspected s);
    let ask (search : Query.Text_index.search) prefix =
      let all reading = attempt (fun () -> found reading (fun () -> lookup s search)) in
      all (search.all ~prefix ~scored:true);
      all (best search ~prefix);
      attempt (fun () -> search.count ~prefix (lookup s search))
    in
    ask (s.index.everything ()) "";
    for _ = 1 to 6 do ask (s.index.search (Query.Text_index.asked (asked ()))) (pick [ "x"; "y" ]) done;
    for _ = 1 to 4 do attempt (fun () -> change s [ "x"; "y" ]) done;
    let rec tidied n = if not (tidy s) then if n = 0 then Hunt_unit.fail "it is never tidy" else tidied (n - 1) in
    attempt (fun () -> tidied 1000)
  done;
  Hunt_unit.check "some of it was noticed" (!damages > 100)

let%test_unit "one that another version wrote is not asked, and seen as wrong" =
  let s = state () in
  write s ~gone:[] ~come:[ ("one", ("x", Bson.doc [ ("a", Bson.str "house") ])) ];
  let head = Option.get (s.memory.table.find "a") in
  edit s (fun table -> table.put "a" ("\127" ^ String.sub head 1 (String.length head - 1)));
  let search = s.index.search (Query.Text_index.asked (Bson.doc [ ("$search", Bson.str "house") ])) in
  Hunt_unit.check "refused" (match search.count ~prefix:"x" (lookup s search) with _ -> false | exception Query.Refused.Refused (38, _) -> true);
  Hunt_unit.check "wrong" (inspected s = ([ None ], 0))

(* What has ten times as many words takes ten times as long, and others go on meanwhile. *)
let%test_unit "very long texts and searches [budget 20s: fifty thousand words in each]" =
  let n = 50_000 and s = with_weights [ ("a", 1) ] "english" in
  let words = List.init n (Printf.sprintf "w%dq") in
  let each f = String.concat " " (List.map f words) and quoted text = "\"" ^ text ^ "\"" in
  let turns = ref 0 in
  let others_go_on what f =
    turns := 0;
    f ();
    Hunt_unit.check (Printf.sprintf "%s: others had %d turns" what !turns) (!turns >= n / 256)
  in
  let comes id text = others_go_on id (fun () -> write s ~gone:[] ~come:[ (id, ("", Bson.doc [ ("a", text) ])) ]) in
  let finds what text ids =
    let search = s.index.search (Query.Text_index.asked (Bson.doc [ ("$search", Bson.str text) ])) in
    others_go_on what (fun () ->
        let found = found (search.all ~prefix:"" ~scored:true) (fun () -> lookup s search) in
        Hunt_unit.check_eq what ~show:(String.concat ", ") ~expected:ids ~got:(List.sort compare (List.map fst found)))
  in
  Query.Pace.make_room := (fun () -> incr turns);
  Fun.protect ~finally:(fun () -> Query.Pace.make_room := ignore) @@ fun () ->
  comes "a long text" (Bson.str (each Fun.id));
  comes "many texts" (Bson.array (List.map Bson.str words));
  write s ~gone:[] ~come:[ ("tea", ("", Bson.doc [ ("a", Bson.str "tea") ])) ];
  finds "words" (each Fun.id) [ "a long text"; "many texts" ];
  finds "a phrase" (quoted (each Fun.id)) [ "a long text" ];
  finds "phrases" ("tea " ^ each (fun word -> quoted ("x" ^ word))) [];
  finds "excluded words" ("tea " ^ each (( ^ ) "-")) [ "tea" ];
  finds "excluded phrases" ("tea " ^ each (fun word -> "-" ^ quoted word)) [ "tea" ]
