(* Whole commands about texts, compared with what a real mongod answered: see texts.txt in ../conformance. *)
open Support

let () = Burrow_text.install ()
let%test_unit "as a real mongod answers" = as_recorded "texts"

let%test_unit "what finds the documents is told, whatever is done with their score" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("a", s "tea") ] ]) ]);
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", s "text") ]); ("name", s "words") ] ]) ]);
      let score = d [ ("s", d [ ("$meta", s "textScore") ]) ] and stage name v = d [ (name, v) ] in
      let pipeline = [ stage "$match" (d [ ("$text", d [ ("$search", s "tea") ]) ]); stage "$sort" score; stage "$project" score ] in
      let answer = run [ ("explain", d [ ("aggregate", s "c"); ("pipeline", l pipeline); ("cursor", d []) ]) ] in
      is "in their order" "stages.0.$cursor.queryPlanner.winningPlan.stage" (s "SORT") answer;
      is "by the index" "stages.0.$cursor.queryPlanner.winningPlan.inputStage.indexName" (s "words") answer)

(* Whoever builds an index has read documents, and waits until it can write what it has found in them. Meanwhile some of these are others by now. *)
let%test_unit "what is changed while an index is built has its new words, and none of the old ones" =
  with_client (fun server _ ->
      let e = Burrow.Databases.get server.databases "t" and size = 3000 in
      let one turns =
        let c = Burrow.Engine.collection e (Printf.sprintf "c%d" turns) in
        ignore (Burrow.Engine.insert_many e c (List.init size (fun n -> d [ ("_id", i n); ("a", s "tea") ])));
        let build () = Burrow.Engine.create_indexes e c [ Query.Key.spec ~name:"words" (d [ ("a", s "text") ]) ] in
        let is_built () = Burrow.Engine.index_names ~unfinished:true c <> Burrow.Engine.index_names c in
        let change tx n = ignore (Burrow.Engine.update e ~tx c ~multi:false ~upsert:false (d [ ("_id", i n) ]) (d [ ("$set", d [ ("a", s "coffee") ]) ])) in
        let others () =
          while not (is_built ()) do Eio.Fiber.yield () done;
          for _ = 1 to turns do Eio.Fiber.yield () done;
          let undone = Burrow.Engine.begin_txn e in
          change undone 1;
          Burrow.Engine.abort_txn e undone;
          let tx = Burrow.Engine.begin_txn e in
          while is_built () && not (Burrow.Engine.others_wait e) do Eio.Fiber.yield () done;
          change tx 2;
          ignore (Burrow.Engine.remove e ~tx c (d [ ("_id", i 3) ]));
          Burrow.Engine.commit_txn e tx
        in
        Eio.Fiber.both build others;
        let with_word word = Burrow.Engine.count e c (d [ ("$text", d [ ("$search", s word) ]) ]) in
        let number what expected got = check_eq (Printf.sprintf "%s, after %d turns" what turns) ~show:string_of_int ~expected ~got in
        number "those that are as they were" (size - 2) (with_word "tea");
        number "the one that was changed" 1 (with_word "coffee");
        check "the index is right" (Burrow.Check.is_sound (Burrow.Engine.check e c))
      in
      List.iter one [ 0; 1; 2; 3 ])
