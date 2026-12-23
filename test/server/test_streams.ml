open Support

(* a client that asks once, and takes what comes *)
let with_stream f =
  let dir = directory () in
  with_server ~dir ~replica_set:(Burrow_server.replica_set "rs") (fun server ->
      Eio.Switch.run @@ fun sw ->
      let flow = Eio.Net.connect ~sw (Eio.Stdenv.net server.env) (`Unix (Filename.concat dir "s")) in
      let from = Eio.Buf_read.of_flow flow ~max_size:1_000_000 and all = 0x10000l in
      let send ~db command =
        let message = Bytes.of_string (Frame.request ~id:7 (d (command @ [ ("$db", s db) ]))) in
        Bytes.set_int32_le message 16 all;
        Eio.Flow.copy_string (Bytes.to_string message) flow
      in
      let before = ref 7 in
      (* the next answer, and whether there is more *)
      let receive () =
        let head = Eio.Buf_read.take 4 from in
        let message = head ^ Eio.Buf_read.take (Frame.length (Bytes.of_string head) 0 - 4) from in
        let number at = Int32.to_int (String.get_int32_le message at) in
        let more = number 16 = 2 in
        check_eq "each answers the one before it" ~show:string_of_int ~expected:!before ~got:(number 8);
        before := if more then number 4 else 7;
        ((Frame.parse message).command, more)
      in
      let rec until_end () = let answer, more = receive () in answer :: (if more then until_end () else []) in
      f server ~send ~receive ~until_end ~leave:(fun () -> Eio.Flow.close flow))

let numbers from to_ = List.init (to_ - from + 1) (fun n -> i (from + n))
let same what expected got = check_eq what ~show:Bson.to_string ~equal:Bson.equal ~expected ~got

let%test_unit "the rest of a cursor comes without being asked for" =
  with_stream (fun server ~send ~receive ~until_end ~leave:_ ->
      let run = Client.run (server.connect ()) ~db:"t" in
      ignore (run [ ("insert", s "c"); ("documents", l (List.map (fun n -> d [ ("_id", n) ]) (numbers 1 12))) ]);
      let first = run [ ("find", s "c"); ("batchSize", i 2) ] in
      let more = [ ("getMore", cursor first); ("collection", s "c"); ("batchSize", i 4) ] in
      send ~db:"t" more;
      same "in batches" (l [ l (numbers 3 6); l (numbers 7 10); l (numbers 11 12) ]) (l (List.map ids (until_end ())));
      send ~db:"t" more;
      same "that is all" (l [ i 43 ]) (l (List.map (get "code") (until_end ())));
      send ~db:"t" [ ("ping", i 1) ];
      check "others are answered once" (not (snd (receive ()))))

let%test_unit "a cursor ends with the connection that has the rest of it" =
  with_stream (fun server ~send ~receive ~until_end:_ ~leave ->
      let run = Client.run (server.connect ()) ~db:"t" in
      let cursors () = get "metrics.cursor.open.total" (run [ ("serverStatus", i 1) ]) in
      let stream = run [ ("aggregate", s "c"); ("pipeline", l [ d [ ("$changeStream", d []) ] ]); ("cursor", d []) ] in
      send ~db:"t" [ ("getMore", cursor stream); ("collection", s "c"); ("maxTimeMS", i 5) ];
      let nothing () = let answer, more = receive () in check "nothing yet" (batch answer = [] && more) in
      nothing ();
      ignore (run [ ("insert", s "c"); ("documents", l [ d [] ]) ]);
      while batch (fst (receive ())) = [] do () done;
      nothing ();
      same "it is there" (i 1) (cursors ());
      leave ();
      while cursors () <> i 0 do Eio.Time.sleep (Eio.Stdenv.clock server.env) 0.001 done)

let%test_unit "a driver is told that nothing has changed, again and again" =
  with_stream (fun server ~send ~receive ~until_end ~leave:_ ->
      let run = Client.run (server.connect ()) ~db:"admin" in
      let hello known ms = [ ("hello", i 1); ("topologyVersion", known); ("maxAwaitTimeMS", i ms) ] in
      let known = get "topologyVersion" (run [ ("hello", i 1) ]) and began = Unix.gettimeofday () in
      let process = get "processId" known in
      let version ?(process = process) counter = d [ ("processId", process); ("counter", Bson.Int64 counter) ] in
      is "after a while" "topologyVersion" known (run (hello known 20));
      check "not before" (Unix.gettimeofday () -. began >= 0.02);
      is "at once, if it knows another server" "topologyVersion" known (run (hello (version ~process:(Object_id "0123456789abcdef01234567") 5L) 60_000));
      refused 31382 (fun () -> run (hello (version 1L) 1));
      refused 31368 (fun () -> run [ ("hello", i 1); ("topologyVersion", known) ]);
      refused 31368 (fun () -> run [ ("hello", i 1); ("maxAwaitTimeMS", i 1) ]);
      send ~db:"admin" (hello known 5);
      for _ = 1 to 3 do let answer, more = receive () in is "each time" "isWritablePrimary" yes answer; check "and goes on" more done;
      server.finish ();
      is "until the end" "code" (i 11600) (List.hd (List.rev (until_end ()))))

let () = exit (run ())
