(* The query engine answers what MongoDB answers. *)

let () =
  Burrow_system.install ();
  List.iter (fun (what, rows) -> Hunt_unit.test_unit what (fun () -> Option.iter Hunt_unit.fail (Answers.differences (rows ())))) Answers.all;
  exit (Hunt_unit.run ())
