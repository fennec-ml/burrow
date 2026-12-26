open Burrow_ppx_rules

let _ = Model.deriver_model
let _ = Collection.(deriver expand)
let () = Ppxlib.Driver.register_transformation "burrow" ~rules:Queries.rules
