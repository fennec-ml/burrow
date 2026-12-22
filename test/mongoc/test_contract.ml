(* A collection on a server does what one in memory and one on disk do. *)

let%test_unit "the contract, on a server [budget 60s: it starts a mongod]" =
  on_replica_set @@ fun ~env ~sw uri ->
  let clock = Eio.Stdenv.clock env in
  (* changes arrive over the network *)
  let settle until =
    let rec go n =
      if n > 0 && not (until ()) then begin
        Eio.Time.sleep clock 0.02;
        go (n - 1)
      end
    in
    go 250
  in
  Contract.run ~settle (Burrow_db.connect_to ~sw (Url.Mongo { uri; db = "contract" }))

let () = exit (Hunt_unit.run ())
