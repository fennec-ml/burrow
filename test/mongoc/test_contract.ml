(* A collection on a server does what one in memory and one on disk do. *)

let%test_unit "the contract, on a server [budget 60s: it starts a mongod]" = on_server ~seconds:60. (fun t -> Contract.run ~settle t.db; Contract.together t.db)

let () = exit (Hunt_unit.run ())
