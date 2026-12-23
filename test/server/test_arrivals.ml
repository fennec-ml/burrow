(* Many sockets at which something arrives now and then. Whoever waits for one hears of all that comes there and of its end, whether he
   is the last who has begun to wait or one of many, and also if he had given up waiting before. *)

open Support

(* all that is written comes in parts, and is read in parts of other sizes *)
let talk arrivals rng text =
  let here, there = Unix.socketpair ~cloexec:true PF_UNIX SOCK_STREAM 0 in
  List.iter Unix.set_nonblock [ here; there ];
  let some n = 1 + Random.State.int rng n and heard = Buffer.create 100 and part = Bytes.create 40 in
  let now_and_then f = if some 3 = 1 then f () in
  let rec say at =
    now_and_then (fun () -> Eio_unix.sleep (float_of_int (some 20) /. 10_000.));
    if at < String.length text then say (at + Unix.write_substring there text at (min (some 60) (String.length text - at)))
  in
  let rec listen () =
    now_and_then (fun () -> Eio.Fiber.first (fun () -> Arrivals.await arrivals here) (fun () -> Eio_unix.sleep 0.0002));
    Arrivals.await arrivals here;
    match Unix.read here part 0 (some 40) with
    | 0 -> ()
    | n -> Buffer.add_subbytes heard part 0 n; listen ()
  in
  Eio.Fiber.both (fun () -> say 0; Unix.close there) (fun () -> listen (); Unix.close here);
  check_eq "all that was said" ~show:Fun.id ~expected:text ~got:(Buffer.contents heard)

let with_arrivals f =
  Eio_main.run @@ fun env ->
  Eio.Time.with_timeout_exn (Eio.Stdenv.clock env) 60. @@ fun () ->
  Eio.Switch.run @@ fun sw -> List.iter (fun alone -> f (Arrivals.make ~sw ~alone)) [ false; true ]

let%test_unit "each hears what arrives at his own" =
  with_arrivals (fun arrivals ->
      (* the numbers of the sockets come again, and some are high *)
      for round = 1 to 5 do
        Eio.Fiber.all
          (List.init 80 (fun n () ->
               let rng = Random.State.make [| round; n |] in
               talk arrivals rng (String.init (Random.State.int rng 1000) (fun k -> Char.chr (97 + ((n + k) mod 26))))))
      done)

let%test_unit "one alone" = with_arrivals (fun arrivals -> List.iter (talk arrivals (Random.State.make [| 1 |])) [ "hello"; ""; String.make 2000 'x' ])

let () = exit (run ())
