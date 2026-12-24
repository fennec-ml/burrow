(* Those who write on from a state for themselves: they see it and what they write, and nobody else sees anything of that. *)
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

let all txn t = List.of_seq (Store.entries_of txn t Store.everything)
let is what expected got = check_eq what ~show:(fun l -> String.concat " " (List.map (fun (k, v) -> k ^ "=" ^ v) l)) ~expected ~got

let with_draft store f =
  let at = Store.begin_read store in
  let draft = Store.draft store at in
  Fun.protect ~finally:(fun () -> Store.abort draft; Store.end_read store at) (fun () -> f at draft)

let%test_unit "what it writes is its own" =
  with_store (fun store ->
      let t = write store (fun txn -> let t = Store.db txn "t" in List.iter (fun k -> Store.put txn t k "1") [ "a"; "b"; "c" ]; t) in
      with_draft store (fun at draft ->
          let mine = Option.get (Store.existing draft "t") in
          Store.put draft mine "b" "2";
          Store.put draft mine "d" "2";
          check "it was there" (Store.del draft mine "a");
          (* others write meanwhile, and wait for nobody *)
          write store (fun txn -> Store.put txn t "a" "9"; Store.put txn t "z" "9");
          let another = write store (fun txn -> let u = Store.db txn "u" in Store.put txn u "x" "y"; u) in
          is "it sees its state and what it wrote" [ ("b", "2"); ("c", "1"); ("d", "2") ] (all draft mine);
          is "its reader sees the state" [ ("a", "1"); ("b", "1"); ("c", "1") ] (all at t);
          check "what is new is not there" (Store.existing draft "u" = None);
          Store.read store (fun txn ->
              is "the others see theirs" [ ("a", "9"); ("b", "1"); ("c", "1"); ("z", "9") ] (all txn t);
              is "and what was made" [ ("x", "y") ] (all txn another)));
      Store.read store (fun txn -> is "nothing of it is left" [ ("a", "9"); ("b", "1"); ("c", "1"); ("z", "9") ] (all txn t)))

let%test_unit "it makes tables, and has children" =
  with_store (fun store ->
      ignore (write store (fun txn -> Store.db txn "t"));
      with_draft store (fun _ draft ->
          let own = Store.db draft "own" in
          Store.put draft own "k" "v";
          let child = Store.child draft in
          Store.put child own "k" "w";
          Store.abort child;
          is "of one that is aborted there is nothing" [ ("k", "v") ] (all draft own);
          let child = Store.child draft in
          Store.put child own "l" "w";
          Store.commit_child child ~into:draft;
          is "and all of the other" [ ("k", "v"); ("l", "w") ] (all draft own);
          Store.clear draft own;
          is "nor when it is emptied" [] (all draft own));
      write store (fun txn -> check "nobody else has the table" (Store.existing txn "own" = None)))

let changes ~was ~now =
  match Store.between ~was ~now with
  | None -> []
  | Some (changes, close) ->
    let rec go () = match Between.next changes with [] -> [] | some -> some @ go () in
    let found = List.map (fun (a, b) -> (Option.map (fun r -> (Raw.key r, Raw.document r)) a, Option.map (fun r -> (Raw.key r, Raw.document r)) b)) (go ()) in
    close ();
    found

module Model = Map.Make (String)

(* Many at a time, each of which goes on as in a map of its own while the file goes on, too. *)
let%test_unit "random writes into several of them" =
  with_store (fun store ->
      Random.init 11;
      let key () = Printf.sprintf "%04d" (Random.int 3000) and value () = String.make (if Random.int 40 = 0 then Random.int 30_000 else Random.int 90) (Char.chr (97 + Random.int 26)) in
      let some_writes put del n = for _ = 1 to n do if Random.int 3 = 0 then del (key ()) else put (key ()) (value ()) done in
      let file = ref Model.empty in
      let t = write store (fun txn -> Store.db txn "t") in
      let into txn table model = some_writes (fun k v -> Store.put txn table k v; model := Model.add k v !model) (fun k -> ignore (Store.del txn table k); model := Model.remove k !model) in
      write store (fun txn -> into txn t file 3000);
      let begin_ () =
        let at = Store.begin_read store in
        let draft = Store.draft store at in
        (at, !file, draft, Option.get (Store.existing draft "t"), ref !file)
      in
      let drafts = Array.init 6 (fun _ -> begin_ ()) in
      let same what model found = check what (List.equal (fun (a, b) (c, d) -> a = c && b = d) (Model.bindings model) found) in
      let end_ (at, was, draft, table, model) =
        same "the state it began with" was (all at t);
        same "and what it made of that" !model (all draft table);
        let net =
          Model.merge (fun _ a b -> if a = b then None else Some (a, b)) was !model |> Model.bindings
          |> List.map (fun (k, (a, b)) -> (Option.map (fun v -> (k, v)) a, Option.map (fun v -> (k, v)) b))
        in
        check "what is not the same" (net = changes ~was:(at, Some t) ~now:(draft, Some table));
        Store.abort draft;
        Store.end_read store at
      in
      for _ = 1 to 400 do
        let k = Random.int (Array.length drafts) in
        match Random.int 10 with
        | 0 -> end_ drafts.(k); drafts.(k) <- begin_ ()
        | 1 | 2 | 3 -> write store (fun txn -> into txn t file (Random.int 60))
        | _ -> let _, _, draft, table, model = drafts.(k) in into draft table model (Random.int 200)
      done;
      Array.iter end_ drafts;
      Store.read store (fun txn -> same "the file" !file (all txn t)))

let%test_unit "it cannot be committed, and a store that is closed ends its reader" =
  eio (fun _ ->
      let dir = directory () in
      Unix.mkdir dir 0o700;
      let store = Store.open_ ~durability:No_sync dir in
      ignore (write store (fun txn -> Store.db txn "t"));
      let at = Store.begin_read store in
      let draft = Store.draft store at in
      ignore (Store.db draft "u");
      (match Store.commit draft with _ -> check "refused" false | exception Burrow_lmdb.Error _ -> ());
      let draft = Store.draft store at in
      ignore (Store.db draft "u");
      Store.close store;
      Store.abort draft;
      check "nothing goes on in it" (match Store.go_on store at ignore with () -> false | exception Store.Closed -> true))

let%test_unit "a large document that is changed again and again takes its room once" =
  with_store (fun store ->
      ignore (write store (fun txn -> Store.db txn "t"));
      with_draft store (fun _ draft ->
          let mine = Option.get (Store.existing draft "t") and large = String.make 15_000_000 'x' in
          for _ = 1 to 100 do Store.put draft mine "a" large done;
          check (Printf.sprintf "%d MB" (Store.drafted draft / 1_000_000)) (Store.drafted draft < 50_000_000)))

let%test_unit "one that is too large is refused, and nothing else is" =
  with_store (fun store ->
      let t = write store (fun txn -> Store.db txn "t") in
      let large = String.make 15_000_000 'x' in
      with_draft store (fun _ draft ->
          let mine = Option.get (Store.existing draft "t") in
          let rec fill n = match Store.put draft mine (string_of_int n) large with () -> fill (n + 1) | exception Query.Refused.Refused (388, _) -> n in
          let n = fill 0 in
          check_eq "about a gigabyte" ~show:string_of_int ~expected:71 ~got:n);
      write store (fun txn -> Store.put txn t "a" "b"))
