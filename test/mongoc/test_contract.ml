(* A collection on a server does what one in memory and one on disk do. *)

open Support

let%test_unit "the contract, on a server" = on_server (fun t -> Contract.run ~settle t.db; Contract.together t.db)
