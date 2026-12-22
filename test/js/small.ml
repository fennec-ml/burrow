(* what a page with live data uses *)
open Burrow_core

let () =
  let c = Minimongo.create () in
  let _ = Minimongo.observe_changes (Minimongo.find c ()) ~added:(fun id d -> print_endline (id ^ Ejson.to_string d)) () in
  ignore (Minimongo.insert c (Bson.doc [ ("n", Bson.int 1) ]))
