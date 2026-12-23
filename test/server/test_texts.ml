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

let () = exit (run ())
