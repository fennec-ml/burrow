(* Whole commands about texts, compared with what a real mongod answered: see texts.txt in ../conformance. *)
open Support

let () = Burrow_text.install ()
let%test_unit "as a real mongod answers" = as_recorded "texts"
let () = exit (run ())
