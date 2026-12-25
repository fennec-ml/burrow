open Burrow_sift
module T = Typed.Make (Memory)

let doc = Bson.doc
let on of_ c = T.open_ (fun _ -> c) of_

type task = { id : string; title : string; done_ : bool; tags : string list }

let f_id = Sift.doc_id
let f_title = Sift.(req "title" (min_len 3 (trim string)))
let f_done = Sift.(req "done" bool)
let f_tags = Sift.(opt_list "tags" (slug string))

let task_codec =
  Sift.(
    seal
      (record (fun id title done_ tags -> { id; title; done_; tags })
      |> field f_id (fun t -> t.id)
      |> field f_title (fun t -> t.title)
      |> field f_done (fun t -> t.done_)
      |> field f_tags (fun t -> t.tags)))

let task_def = Collection.v "ttasks" task_codec ~indexes:[ Index.asc f_done ]

let%test "insert validates (Invalid collects); find round-trips; Filter/M compile to real queries" =
  let h = on task_def (Minimongo.create ()) in
  let id1 = T.insert h { id = ""; title = "  Buy milk "; done_ = false; tags = [ "errand" ] } in
  let _ = T.insert h { id = ""; title = "Walk dog"; done_ = true; tags = [] } in
  (match T.insert h { id = ""; title = "x"; done_ = false; tags = [ "Bad Tag" ] } with
  | exception Sift.Invalid es -> List.length es = 2 (* short title AND non-slug tag — both collected *)
  | _ -> false)
  && (match T.find h ~where:Filter.[ eq f_done false ] () with
     | [ t ] -> t.title = "Buy milk" (* the trim normalizer ran on the write *) && t.id = id1
     | _ -> false)
  && (match T.find h ~where:[ Filter.has f_tags "errand" ] () with [ t ] -> t.id = id1 | _ -> false)
  && T.count h () = 2
  && (T.update h ~where:Filter.[ eq f_id id1 ] Update.(all [ set f_done true; push f_tags "today" ]) = 1
     && match T.find_one h ~where:Filter.[ eq f_id id1 ] () with
        | Some t -> t.done_ && t.tags = [ "errand"; "today" ]
        | None -> false)
  && T.remove h ~where:Filter.[ eq f_done true ] = 2

let%test "what does not fit the type is left out, counted, and told once for each kind" =
  let said = ref [] and before = !Typed.notice in
  Typed.notice := (fun line -> said := line :: !said);
  Fun.protect ~finally:(fun () -> Typed.notice := before) @@ fun () ->
  let c = Minimongo.create () in
  List.iter (fun id -> ignore (Memory.insert c (doc [ ("_id", Bson.str id); ("title", Bson.int 42) ]))) [ "a"; "b"; "c" ];
  let h = on (Collection.v "old tasks" task_codec) c in
  ignore (T.insert h { id = "good"; title = "Good one"; done_ = false; tags = [] });
  let found = List.map (fun t -> t.id) (T.find h ()) in
  ignore (T.find h ()); ignore (T.find_one h ~where:[ Filter.eq f_id "b" ] ());
  Hunt_unit.check_eq "found" ~expected:[ "good" ] ~got:found;
  Hunt_unit.check_eq "counted" ~expected:4 ~got:(T.count h ());
  match !said with
  | [ line ] -> List.for_all (Hunt_unit.contains line) [ "old tasks"; "title"; "done"; "left out" ]
  | lines -> Hunt_unit.fail (String.concat "\n" ("said " :: lines))

let%test "the model's $jsonSchema is INSTALLED at attach — bad writes are rejected (mongod parity)" =
  let h = on task_def (Minimongo.create ()) in
  let _ = T.insert h { id = ""; title = "Valid one"; done_ = false; tags = [] } in
  (* a write that bypasses the codec (the escape hatch) but violates the SHAPE — title is an int — is
     rejected in-engine, exactly as mongod's installed $jsonSchema validator would reject it *)
  let wrong_type =
    match Memory.insert (T.collection h) (Bson.doc [ ("title", Bson.int 7); ("done", Bson.bool false) ]) with
    | exception Refused.Refused (121, _) -> true
    | _ -> false
  in
  (* a refinement rode into the schema too: [min_len 3] became minLength, so "x" is rejected *)
  let too_short =
    match Memory.insert (T.collection h) (Bson.doc [ ("title", Bson.str "x"); ("done", Bson.bool false) ]) with
    | exception Refused.Refused (121, _) -> true
    | _ -> false
  in
  wrong_type && too_short && T.count h () = 1 (* only the one valid insert landed *)

let%test "validator is MODERATE — a doc that was already invalid stays updatable" =
  let backend = Minimongo.create () in
  let bad_id = Minimongo.insert backend (Bson.doc [ ("title", Bson.int 99) ]) in (* legacy garbage, pre-validator *)
  let h = on task_def backend in
  (* moderate validationLevel: an update to a doc that did not satisfy the schema is NOT re-validated *)
  match T.update h ~where:Filter.[ eq f_id bad_id ] Update.(all [ set f_done true ]) with
  | n -> n = 1
  | exception Refused.Refused (121, _) -> false

let%test "extended typed surface: Filter matchers, M modifiers, Sort, upsert, distinct all compile + run" =
  let h = on task_def (Minimongo.create ()) in
  let _ = T.insert h { id = ""; title = "Apple"; done_ = false; tags = [ "fruit"; "red" ] } in
  let _ = T.insert h { id = ""; title = "Banana"; done_ = true; tags = [ "fruit" ] } in
  (* Filter: nin / regex / size / contains_all *)
  let q_nin = List.length (T.find h ~where:[ Filter.nin f_title [ "Apple" ] ] ()) = 1 in
  let q_re = match T.find h ~where:[ Filter.regex f_title "^App" ] () with [ t ] -> t.title = "Apple" | _ -> false in
  let q_all = List.length (T.find h ~where:[ Filter.contains_all f_tags [ "fruit"; "red" ] ] ()) = 1 in
  let q_size = List.length (T.find h ~where:[ Filter.size f_tags 1 ] ()) = 1 in
  (* Sort: typed keys *)
  let sorted = List.map (fun t -> t.title) (T.find h ~sort:Sort.(by [ asc f_title ]) ()) = [ "Apple"; "Banana" ] in
  (* M: pop / pull_all / set; typed selector *)
  let _ = T.update h ~where:[ Filter.eq f_title "Apple" ] Update.(all [ set f_done true; pop_last f_tags ]) in
  let popped = match T.find_one h ~where:[ Filter.eq f_title "Apple" ] () with Some t -> t.tags = [ "fruit" ] && t.done_ | None -> false in
  (* upsert: matched path updates; a fresh selector inserts *)
  let n1 = T.update h ~upsert:true ~multi:false ~where:[ Filter.eq f_title "Cherry" ] Update.(all [ set f_done false; set_on_insert f_title "Cherry" ]) in
  let inserted = n1 = 1 && T.count h () = 3 in
  (* distinct: typed values of a field *)
  let titles = List.sort compare (T.distinct h f_title ()) in
  q_nin && q_re && q_all && q_size && sorted && popped && inserted && titles = [ "Apple"; "Banana"; "Cherry" ]

(* it would be taken for the whole new document otherwise, and what a form has not changed would be lost *)
let%test "a change with nothing in it leaves the documents as they are" =
  let h = on task_def (Minimongo.create ()) in
  List.iter (fun title -> ignore (T.insert h { id = ""; title; done_ = false; tags = [ "fruit" ] })) [ "Apple"; "Banana" ];
  let before = T.find h () in
  T.update h ~where:[] (Update.all []) = 2
  && T.update h ~upsert:true ~where:[ Filter.eq f_title "Apple" ] (Update.all []) = 1
  && T.find h () = before

(* a filter that is not understood would be every document, and a change the whole new one *)
let%test "raw hands down what it gets, and what is no filter, no order or no change is refused" =
  let is_refused raw b = match raw b with exception Invalid_argument _ -> true | _ -> false in
  let by_meaning = doc [ ("title", doc [ ("$meta", Bson.str "textScore") ]) ] in
  is_refused Filter.raw (Bson.str "Apple") && is_refused Sort.raw (Bson.str "title")
  && is_refused Update.raw (doc [ ("title", Bson.str "Cherry") ]) && is_refused Update.raw (Bson.Array [])
  && Sort.to_bson (Sort.raw by_meaning) = by_meaning
  && (let h = on task_def (Minimongo.create ()) in
      ignore (T.insert h { id = ""; title = "Apple"; done_ = false; tags = [] });
      T.count h ~where:[ Filter.any [] ] () = 0 && T.count h ~where:[ Filter.any [ Filter.eq f_title "Apple" ] ] () = 1)

(* what a document has not is read as [None], as an empty list or as the default, and it is found by that *)
module Fox = struct
  type t = { id : string; city : string option; tags : string list; rank : int }

  let city = Sift.(opt "city" string) and tags = Sift.(opt_list "tags" string) and rank = Sift.(dft "rank" int 1)
  let codec =
    Sift.(seal (record (fun id city tags rank -> { id; city; tags; rank })
      |> field doc_id (fun f -> f.id) |> field city (fun f -> f.city) |> field tags (fun f -> f.tags) |> field rank (fun f -> f.rank)))
end

let foxes () =
  let h = on (Collection.v "foxes" Fox.codec) (Minimongo.create ()) in
  let raw id fields = ignore (Memory.insert (T.collection h) (doc (("_id", Bson.str id) :: fields))) in
  ignore (T.insert h { Fox.id = "ada"; city = Some "Oslo"; tags = [ "red"; "fast" ]; rank = 3 });
  ignore (T.insert h { Fox.id = "bob"; city = None; tags = []; rank = 1 });
  raw "old" []; raw "new" [ ("tags", Bson.array []); ("rank", Bson.int 2) ];
  h

let%test "a filter finds a document by what the model reads, also where the document has nothing" =
  let h = foxes () in
  let all = T.find h () in
  let holds filter meant = List.sort compare (T.find h ~where:[ filter ] ()) = List.sort compare (List.filter meant all) in
  List.for_all Fun.id
    Filter.[ holds (eq Fox.tags []) (fun f -> f.tags = []); holds (ne Fox.tags []) (fun f -> f.tags <> []);
             holds (size Fox.tags 0) (fun f -> f.tags = []); holds (size Fox.tags 2) (fun f -> List.length f.tags = 2);
             holds (in_ Fox.tags [ []; [ "blue" ] ]) (fun f -> f.tags = []); holds (nin Fox.tags [ [] ]) (fun f -> f.tags <> []);
             holds (contains_all Fox.tags []) (fun _ -> true); holds (contains_all Fox.tags [ "red" ]) (fun f -> List.mem "red" f.tags);
             holds (eq Fox.city None) (fun f -> f.city = None); holds (ne Fox.city None) (fun f -> f.city <> None);
             holds (in_ Fox.city [ None; Some "Bern" ]) (fun f -> f.city = None); holds (nin Fox.city [ None ]) (fun f -> f.city <> None);
             holds (ne Fox.city (Some "Oslo")) (fun f -> f.city <> Some "Oslo");
             holds (eq Fox.rank 1) (fun f -> f.rank = 1); holds (ne Fox.rank 1) (fun f -> f.rank <> 1); holds (eq Fox.rank 3) (fun f -> f.rank = 3);
             holds (lt Fox.rank 2) (fun f -> f.rank < 2); holds (lte Fox.rank 1) (fun f -> f.rank <= 1);
             holds (gt Fox.rank 1) (fun f -> f.rank > 1); holds (gte Fox.rank 1) (fun f -> f.rank >= 1); holds (gt Fox.rank 0) (fun f -> f.rank > 0) ]

let%test "a list of lists is empty when it has no list in it, and not when it has an empty one" =
  let cells = Sift.(opt_list "cells" (list int)) and marks = Sift.(opt_list "marks" (option string)) in
  let codec = Sift.(seal (record (fun id c m -> (id, c, m)) |> field doc_id (fun (id, _, _) -> id) |> field cells (fun (_, c, _) -> c) |> field marks (fun (_, _, m) -> m))) in
  let h = on (Collection.v "boards" codec) (Minimongo.create ()) in
  List.iter (fun board -> ignore (T.insert h board)) [ ("a", [], []); ("b", [ [] ], [ None ]); ("c", [ []; [ 1 ] ], [ Some "x"; None ]); ("d", [ [ 1 ] ], [ Some "x" ]) ];
  ignore (Memory.insert (T.collection h) (doc [ ("_id", Bson.str "e"); ("cells", Bson.array []); ("marks", Bson.array []) ]));
  let all = T.find h () in
  let holds filter meant = List.sort compare (T.find h ~where:[ filter ] ()) = List.sort compare (List.filter meant all) in
  List.length all = 5
  && List.for_all Fun.id
       Filter.[ holds (eq cells []) (fun (_, c, _) -> c = []); holds (ne cells []) (fun (_, c, _) -> c <> []); holds (size cells 0) (fun (_, c, _) -> c = []);
                holds (eq cells [ [] ]) (fun (_, c, _) -> c = [ [] ]); holds (in_ cells [ []; [ [] ] ]) (fun (_, c, _) -> c = [] || c = [ [] ]);
                holds (nin cells [ []; [ [] ] ]) (fun (_, c, _) -> not (c = [] || c = [ [] ]));
                holds (has cells []) (fun (_, c, _) -> List.mem [] c); holds (contains_all cells [ []; [ 1 ] ]) (fun (_, c, _) -> List.mem [] c && List.mem [ 1 ] c);
                holds (eq marks []) (fun (_, _, m) -> m = []); holds (ne marks []) (fun (_, _, m) -> m <> []); holds (has marks None) (fun (_, _, m) -> List.mem None m) ]

let%test "contains is a search for what somebody typed, and not a pattern" =
  let def = Collection.v "books" Sift.(seal (record (fun id title -> (id, title)) |> field doc_id fst |> field (req "title" string) snd)) in
  let h = on def (Minimongo.create ()) and title = Sift.(req "title" string) in
  let titles = [ "C++ (2nd ed.)"; "A c** story"; "[Draft] 50% \\ $5 ^ {a|b}?"; "the dunes" ] in
  List.iter (fun title -> ignore (T.insert h ("", title))) titles;
  let found typed = List.length (T.find h ~where:[ Filter.contains title typed ] ()) in
  List.for_all (fun title -> found title = 1 && found (String.uppercase_ascii title) = 1) titles
  && List.map found [ ""; "c++ ("; "c**"; "."; "DUNES"; "50% \\ $5 ^ {A|B}?"; "a\000"; "\xff" ] = [ 4; 1; 1; 1; 1; 1; 0; 0 ]

let%test "a change to None or to an empty list takes the field away, as a save does" =
  let h = foxes () in
  let ada change =
    ignore (T.update h ~where:[ Filter.eq Sift.doc_id "ada" ] change);
    match Memory.find_one (T.collection h) (Backend.query ~selector:(doc [ ("_id", Bson.str "ada") ]) ()) with Some d -> List.map fst (Bson.fields d) | None -> []
  in
  ada (Update.set Fox.city None) = [ "_id"; "tags"; "rank" ]
  && ada Update.(all [ set Fox.tags []; set_on_insert Fox.city None; max Fox.city None ]) = [ "_id"; "rank" ]
  && ada (Update.set Fox.city (Some "Bern")) = [ "_id"; "rank"; "city" ]
  && ada (Update.min Fox.city None) = [ "_id"; "rank" ]

let%test "a change is checked as a save is: all that is wrong is told, and nothing is written" =
  let h = on task_def (Minimongo.create ()) in
  let id = T.insert h { id = ""; title = "Apple"; done_ = false; tags = [ "fruit" ] } in
  let wrong change = match T.update h ~where:[] change with exception Sift.Invalid es -> List.map (fun (e : Sift.error) -> String.concat "." e.path) es | _ -> [] in
  wrong Update.(all [ set f_title " a "; set f_done true; push f_tags "RED" ]) = [ "title"; "tags.0" ]
  && wrong (Update.add_to_set f_tags "") = [ "tags.0" ]
  && T.find h () = [ { id; title = "Apple"; done_ = false; tags = [ "fruit" ] } ]
  && T.update h ~where:[] Update.(all [ set f_title " Pear "; push f_tags "red" ]) = 1
  && T.find h () = [ { id; title = "Pear"; done_ = false; tags = [ "fruit"; "red" ] } ]

type usr = { id : string; email : string; team : string }
let uf_id = Sift.doc_id
let uf_email = Sift.(req "email" string)
let uf_team = Sift.(req "team" string)
let usr_codec =
  Sift.(seal (record (fun id email team -> { id; email; team })
    |> field uf_id (fun u -> u.id) |> field uf_email (fun u -> u.email) |> field uf_team (fun u -> u.team)))

let%test "index reconcile: declared indexes are created at attach; unique is enforced in-memory" =
  let def = Collection.v "usrs1" usr_codec ~indexes:Index.[ unique (asc uf_email); asc uf_team ] in
  let h = on def (Minimongo.create ()) in
  let names = List.sort compare (Memory.index_names (T.collection h)) in
  let created = names = List.sort compare [ Index.name Index.(unique (asc uf_email)); Index.name Index.(asc uf_team) ] in
  let _ = T.insert h { id = ""; email = "a@x.io"; team = "red" } in
  (* a second insert with the SAME email violates the unique index — enforced in-memory (parity) *)
  let dup_rejected = match T.insert h { id = ""; email = "a@x.io"; team = "blue" } with
    | exception Sift.Invalid [ { path = [ "email" ]; code = "taken"; _ } ] -> true
    | _ -> false in
  let other_ok = (try ignore (T.insert h { id = ""; email = "b@x.io"; team = "red" }); true with _ -> false) in
  created && dup_rejected && other_ok

let%test "index reconcile: re-attach is idempotent; a removed declaration DROPS the one that is gone" =
  let backend = Minimongo.create () in
  let d1 = Collection.v "usrs2" usr_codec ~indexes:Index.[ unique (asc uf_email); asc uf_team ] in
  let _ = on d1 backend in
  let n1 = List.length (Minimongo.index_names backend) in
  (* re-attach the SAME declaration → idempotent (no new indexes) *)
  let _ = on d1 backend in
  let n2 = List.length (Minimongo.index_names backend) in
  (* a NARROWER declaration (team dropped) → the team index is a one that is gone, auto-dropped *)
  let d2 = Collection.v "usrs2" usr_codec ~indexes:Index.[ unique (asc uf_email) ] in
  let _ = on d2 backend in
  let after = Minimongo.index_names backend in
  n1 = 2 && n2 = 2 && after = [ Index.name Index.(unique (asc uf_email)) ]

let%test "index declarations of one collection add up, and the same one again counts once" =
  let def = Collection.v "usrs3" usr_codec in
  Collection.index def Index.[ unique (asc uf_email) ];
  Collection.index def Index.[ asc uf_team ];
  Collection.index def Index.[ asc uf_team ];
  let h = on def (Minimongo.create ()) in
  List.sort compare (Memory.index_names (T.collection h)) = [ "fx_m_team_1"; "fx_u_email_1" ]

let%test "an index of columns is declared like the others, whether the database has such or not" =
  let h = on (Collection.v "usrs5" usr_codec ~indexes:Index.[ columns [ asc uf_team; asc uf_email ]; asc uf_team ]) (Minimongo.create ()) in
  let teams () = List.length (T.find h ~where:[ Filter.eq uf_team "red" ] ()) in
  ignore (T.insert h { id = ""; email = "a@x.io"; team = "red" });
  teams () = 1 && List.mem "fx_m_team_1" (Memory.index_names (T.collection h))
  && (match on (Collection.v "usrs6" usr_codec ~indexes:Index.[ unique (columns [ asc uf_team ]) ]) (Minimongo.create ()) with
      | exception Invalid_argument why -> Hunt_unit.contains why "neither unique"
      | _ -> false)

let%test "a unique index is for those that have a value: any number may be without one" =
  let nick = Sift.(opt "nick" string) and mails = Sift.(opt_list "mails" string) and badge = Sift.(opt "badge" int) in
  let codec =
    Sift.(seal (record (fun id nick mails badge -> (id, nick, mails, badge)) |> field uf_id (fun (id, _, _, _) -> id) |> field nick (fun (_, n, _, _) -> n)
      |> field mails (fun (_, _, m, _) -> m) |> field badge (fun (_, _, _, b) -> b)))
  in
  let h = on (Collection.v "usrs4" codec ~indexes:Index.[ unique (asc nick); unique (asc mails); unique (compound [ asc uf_id; desc badge ]) ]) (Minimongo.create ()) in
  let taken row = match T.insert h row with exception Sift.Invalid [ { code = "taken"; _ } ] -> false | _ -> true in
  taken ("a", None, [], None) && taken ("b", None, [], None) && taken ("c", Some "rusty", [ "c@x.io"; "r@x.io" ], Some 1)
  && (not (taken ("d", Some "rusty", [], None))) && (not (taken ("d", None, [ "r@x.io" ], None)))
  && (* whoever gives their last address back has an empty list in the database, and none *)
  List.for_all (fun (id, mail) -> T.update h ~where:[ Filter.eq uf_id id ] (Update.push mails mail) = 1 && T.update h ~where:[ Filter.eq uf_id id ] (Update.pull mails mail) = 1)
    [ ("a", "a@x.io"); ("b", "b@x.io") ]

let titles h ?where () = List.map (fun t -> t.title) (T.find h ?where ~sort:(Sort.asc f_title) ())

let%test "create returns what is stored, and save makes a document or takes its place" =
  let h = on task_def (Minimongo.create ()) in
  let made = T.create h { id = ""; title = "  Dig  "; done_ = false; tags = [] } in
  Memory.(ignore (update (T.collection h) (doc []) (doc [ ("$set", doc [ ("unknown", Bson.int 1) ]) ])));
  let saved = T.save h { made with title = "Dig deeper"; tags = [ "sand" ] } in
  ignore (T.save h { saved with id = "mine" });
  let new_one = T.save h { made with id = ""; title = "Another" } in
  made.title = "Dig" && made.id <> "" && new_one.id <> "" && new_one.id <> made.id
  && titles h () = [ "Another"; "Dig deeper"; "Dig deeper" ]
  && Memory.count (T.collection h) (doc [ ("unknown", Bson.int 1); ("title", Bson.str "Dig deeper") ]) = 1
  && T.save h { saved with tags = [] } = { saved with tags = [] }
  && Memory.count (T.collection h) (doc [ ("tags", doc [ ("$exists", Bson.Bool false) ]) ]) = 2

let%test "several at once, some of them, and what a pipeline makes" =
  let h = on task_def (Minimongo.create ()) in
  let task title done_ tags = { id = title; title; done_; tags } in
  let ids = T.insert_many h [ task "one" true [ "a" ]; task "two" false [ "a"; "b" ]; task "three" false [] ] in
  let row = Sift.(record (fun d n -> (d, n)) |> field (req "_id" bool) fst |> field (req "n" int) snd |> seal) in
  let group = doc [ ("$group", doc [ ("_id", Bson.str "$done"); ("n", doc [ ("$sum", Bson.int 1) ]) ]) ] in
  ids = [ "one"; "two"; "three" ]
  && List.sort compare (T.aggregate h row [ group ]) = [ (false, 2); (true, 1) ]
  && T.aggregate h row ~where:[ Filter.eq f_done true ] [ group ] = [ (true, 1) ]
  && (match T.aggregate h Sift.int [ group ] with exception Failure why -> Hunt_unit.contains why "ttasks" | _ -> false)
  && List.sort compare (T.distinct h (Sift.each f_tags) ()) = [ "a"; "b" ]
  && titles h ~where:[ Filter.has f_tags "a" ] () = [ "one"; "two" ]
  && List.map (fun t -> t.title) (T.find h ~sort:(Sort.desc f_title) ~skip:1 ~limit:1 ()) = [ "three" ]

let%test "between has what differs, and nothing else" =
  let before = { id = "a"; title = "Apple"; done_ = false; tags = [ "red" ] } in
  let change after = Update.to_bson (Update.between task_codec before after) in
  change before = doc [ ("$set", doc []) ]
  && change { before with done_ = true; tags = [] } = doc [ ("$set", doc [ ("done", Bson.Bool true) ]); ("$unset", doc [ ("tags", Bson.str "") ]) ]
