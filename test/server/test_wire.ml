(* What clients do with their connections: parts of messages, many at once, large ones, lengths that are not true, and an end in the
   middle. Whatever one does, the others go on. *)

open Support

let request ?(id = 1) command = Frame.request ~id (d (command @ [ ("$db", s "t") ]))
let ping ?(more = []) id = request ~id (("ping", i 1) :: more)

(* the number of the message that is answered, and the answer *)
let answer t =
  let whole = message t in
  match (Frame.parse whole).command with
  | Ok answer -> (Int32.to_int (String.get_int32_le whole 8), answer)
  | Error (_, why) -> fail why

let gone t = match Eio.Buf_read.any_char t.from with _ -> false | exception (End_of_file | Eio.Io _) -> true
let fine what id t = let to_, answer = answer t in check_eq what ~show:string_of_int ~expected:id ~got:to_; is what "ok" (i 1) answer
let others_go_on server = is "others go on" "ok" (i 1) (Client.run (server.connect ()) ~db:"t" [ ("ping", i 1) ])
let connections server = match get "connections.current" (Client.run (server.connect ()) ~db:"admin" [ ("serverStatus", i 1) ]) with Int n -> n | _ -> fail "no number"

let%test_unit "a message in parts" =
  with_server (fun server ->
      let t = socket server and whole = ping 7 in
      for n = 1 to String.length whole - 1 do
        t.write (String.sub whole 0 n);
        Eio_unix.sleep 0.0005;
        t.write (String.sub whole n (String.length whole - n));
        fine (Printf.sprintf "after %d bytes" n) 7 t
      done;
      String.iter (fun c -> t.write (String.make 1 c); Eio.Fiber.yield ()) whole;
      fine "each byte alone" 7 t)

let%test_unit "several at once" =
  with_server (fun server ->
      let t = socket server in
      t.write (String.concat "" (List.init 500 ping));
      for id = 0 to 499 do fine "in their order" id t done;
      (* across every place where the room for them ends *)
      for n = 8060 to 8200 do
        t.write (ping n ~more:[ ("comment", s (String.make n 'x')) ] ^ ping 1 ^ ping 2);
        List.iter (fun id -> fine "a large one and two small ones" id t) [ n; 1; 2 ]
      done)

let%test_unit "large ones, there and back" =
  with_server (fun server ->
      let t = socket server in
      let text = String.init 12_000_000 (fun n -> Char.chr (97 + (n * n / 7 mod 26))) in
      let whole = request ~id:3 [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 1); ("text", s text) ] ]) ] in
      let rec parts at n = if at < String.length whole then begin let size = min n (String.length whole - at) in t.write (String.sub whole at size); parts (at + size) (1 + (n * 7 mod 1_000_003)) end in
      parts 0 1000;
      fine "written" 3 t;
      t.write (request ~id:4 [ ("find", s "c") ]);
      let _, found = answer t in
      check "and read" (get "cursor.firstBatch.0.text" found = s text))

let%test_unit "lengths that are not true" =
  with_server ~max_message_bytes:100_000 (fun server ->
      let whole = ping 1 in
      let with_length n = int32 n ^ String.sub whole 4 (String.length whole - 4) in
      List.iter
        (fun n -> let t = socket server in t.write (with_length n); check (Printf.sprintf "%d bytes" n) (gone t))
        [ 0; 1; 15; 16; -1; Int32.to_int Int32.min_int; Int32.to_int Int32.max_int; 100_001; 48_000_000 ];
      let t = socket server in
      t.write "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n";
      check "another protocol" (gone t);
      others_go_on server)

let%test_unit "a driver that is too old hears so" =
  with_server (fun server ->
      let t = socket server and body = int32 0 ^ "t.c\000" ^ int32 0 ^ int32 0 ^ Codec.encode (d []) in
      t.write (int32 (16 + String.length body) ^ int32 5 ^ int32 0 ^ int32 2004 ^ body);
      let said = fst (Codec.decode_at (message t) 36) in
      is "where it looks for it" "code" (i 5739101) said;
      check "in words" (get "$err" said <> Null);
      t.write (ping 6);
      fine "and can ask again" 6 t)

let%test_unit "the end in the middle" =
  with_server (fun server ->
      let whole = ping 1 and before = connections server in
      for n = 0 to String.length whole do
        let t = socket server in
        t.write (String.sub whole 0 n);
        t.close ()
      done;
      let rec wait tries = if connections server > before + 3 then if tries = 0 then fail "they stay" else begin Eio_unix.sleep 0.01; wait (tries - 1) end in
      wait 500;
      check "that is no mistake" (List.for_all (fun (e : Event.t) -> match e.what with Broken _ | Failed _ -> false | _ -> true) !(server.events)))

(* each byte of a command as something else, over the wire *)
let%test_unit "a byte that is wrong" =
  with_server ~seconds:60. (fun server ->
      let whole = request [ ("find", s "c"); ("filter", d [ ("a", d [ ("$in", l [ i 1; s "x" ]) ]) ]); ("limit", i 1) ] in
      for at = 4 to String.length whole - 1 do
        List.iter
          (fun change ->
            let t = socket server and b = Bytes.of_string whole in
            Bytes.set_uint8 b at (Bytes.get_uint8 b at lxor change);
            t.write (Bytes.to_string b);
            (* an answer is wanted unless the flags say otherwise *)
            if at < 16 || at > 19 then (match answer t with _, answer -> check "it is known what is wrong" (get "code" answer <> i 1) | exception (End_of_file | Eio.Io _) -> ());
            t.close ())
          [ 1; 0x80; 0xff ]
      done;
      others_go_on server)

let%test_unit "one that is wrong is answered, and the next is as good as ever" =
  with_server (fun server ->
      let t = socket server in
      let deep = int32 0 ^ "\000" ^ nested 100_000 in
      t.write (int32 (16 + String.length deep) ^ int32 5 ^ int32 0 ^ int32 2013 ^ deep ^ ping 6);
      let to_, first = answer t in
      check "to that one" (to_ = 5);
      is "too deep" "code" (i 15) first;
      fine "the next" 6 t)

let%test_unit "one that does not read its answers holds up nobody" =
  with_client (fun server run ->
      let large = s (String.make 1_000_000 'x') in
      ignore (run [ ("insert", s "c"); ("documents", l (List.init 15 (fun n -> d [ ("_id", i n); ("large", large) ]))) ]);
      let slow = List.init 5 (fun _ -> let t = socket server in t.write (request ~id:9 [ ("find", s "c") ]); t) in
      for n = 1 to 200 do ignore (run [ ("insert", s "other"); ("documents", l [ d [ ("_id", i n) ] ]) ]) done;
      is "all are written" "n" (i 200) (run [ ("count", s "other") ]);
      List.iter (fun t -> let _, all = answer t in check "it is there when they come for it" (List.length (batch all) = 15)) slow)

let%test_unit "a client that goes away wants no answer" =
  with_client (fun server run ->
      let e = Burrow.Databases.get server.databases "t" in
      let c = Burrow.Engine.collection e "c" in
      ignore (Burrow.Engine.insert_many e c (List.init 5000 (fun n -> d [ ("_id", i n) ])));
      let sum = d [ ("input", d [ ("$range", l [ i 0; i 2000 ]) ]); ("initialValue", i 0); ("in", d [ ("$add", l [ s "$$value"; s "$$this" ]) ]) ] in
      let forever = request [ ("count", s "c"); ("query", d [ ("$expr", d [ ("$lt", l [ d [ ("$reduce", sum) ]; i 0 ]) ]) ]) ] in
      let counting () = List.length (match get "inprog" (Client.run (server.connect ()) ~db:"admin" [ ("currentOp", i 1); ("command.count", s "c") ]) with Array l -> l | _ -> []) in
      let t = socket server in
      t.write forever;
      while counting () = 0 do Eio.Fiber.yield () done;
      t.close ();
      let rec wait tries = if counting () > 0 then if tries = 0 then fail "it goes on" else begin Eio.Fiber.yield (); wait (tries - 1) end in
      wait 200;
      is "others go on" "n" (i 5000) (run [ ("count", s "c") ]))

let%test_unit "who has not logged in cannot send much" =
  with_server ~users:[ Burrow_server.user "ada" ~password:"secret" ] (fun server ->
      let much = [ ("ping", i 1); ("comment", s (String.make 70_000 'x')) ] in
      let t = socket server in
      check "it is not taken in" (match t.write (request much) with () -> gone t | exception Eio.Io _ -> true);
      is "but from who has" "ok" (i 1) (Client.run (server.connect ~login:("ada", "secret") ()) ~db:"t" much))

let%test_unit "the server's own end" =
  let dir = directory () in
  with_server ~dir (fun server ->
      let client = server.connect () in
      let ping () = ignore (Client.run client ~db:"t" [ ("ping", i 1) ]) in
      ping ();
      server.finish ();
      refused 11600 ping;
      check_raises "nobody gets in" (function Eio.Io _ -> true | _ -> false) (fun () -> server.connect ()));
  check "its socket is gone" (not (Sys.file_exists (Filename.concat dir "s")))

let%test_unit "no more connections than there may be" =
  with_server ~max_connections:3 (fun server ->
      let all = List.init 3 (fun _ -> let t = socket server in t.write (ping 1); fine "one of them" 1 t; t) in
      let fourth = socket server in
      check "the fourth is turned away" (gone fourth);
      check "and that is told" (List.exists (fun (e : Event.t) -> e.what = Turned_away) !(server.events));
      (List.hd all).close ();
      let rec again tries =
        let t = socket server in
        match t.write (ping 2); answer t with
        | _, answer -> is "when one has gone another can come" "ok" (i 1) answer
        | exception (End_of_file | Eio.Io _) -> if tries = 0 then fail "it is still turned away" else begin Eio_unix.sleep 0.005; again (tries - 1) end
      in
      again 500)

let%test_unit "no more cursors than there may be" =
  with_client (fun _ run ->
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("_id", i 1) ]; d [ ("_id", i 2) ] ]) ]);
      let open_ () = run [ ("find", s "c"); ("batchSize", i 0) ] in
      let first = cursor (open_ ()) in
      for _ = 2 to 10_000 do ignore (open_ ()) done;
      refused 146 open_;
      ignore (run [ ("killCursors", s "c"); ("cursors", l [ first ]) ]);
      ignore (open_ ()))

let () = exit (run ())
