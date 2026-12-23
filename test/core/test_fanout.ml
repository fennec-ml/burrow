open Burrow_core
module F = Fanout

let%test "events deliver in publish order; a dead sub is skipped" =
  let f = F.create () in
  let got = ref [] in
  let s1 = F.subscribe f (fun e -> got := e :: !got) in
  let s2 = F.subscribe f (fun _ -> ()) in
  F.publish f 1;
  F.publish f 2;
  F.unsubscribe f s2;
  F.publish f 3;
  F.unsubscribe f s1;
  F.publish f 4;
  (* delivered only while alive, in order *)
  List.rev !got = [ 1; 2; 3 ] && F.count f = 0

let%test "on_drained fires immediately when idle, and only AFTER the drain when busy" =
  let f = F.create () in
  let order = ref [] in
  let _ = F.subscribe f (fun e -> order := ("ev" ^ string_of_int e) :: !order) in
  (* idle → immediate *)
  F.on_drained f (fun () -> order := "idle" :: !order);
  let idle_now = !order = [ "idle" ] in
  (* enqueue without pumping (a producer mid-commit), register the fence, then pump: the fence must
     fire after the delivery, not before *)
  F.enqueue f 1;
  F.on_drained f (fun () -> order := "drained" :: !order);
  let deferred = !order = [ "idle" ] in
  F.pump f;
  idle_now && deferred && List.rev !order = [ "idle"; "ev1"; "drained" ]

let%test "a re-entrant publish from inside a delivery is delivered after, not lost (single drainer)" =
  let f = F.create () in
  let got = ref [] in
  let fired = ref false in
  let _ =
    F.subscribe f (fun e ->
        got := e :: !got;
        if not !fired then begin
          fired := true;
          F.publish f 99 (* re-entrant: we ARE the drainer; this enqueues and is drained next *)
        end)
  in
  F.publish f 1;
  List.rev !got = [ 1; 99 ]

let%test "whatever one of them raises, all are told of what comes" =
  let f = F.create () in
  let got = ref [] in
  let _ = F.subscribe f (function 1 -> raise Out_of_memory | 2 -> raise Stack_overflow | 3 -> failwith "three" | _ -> ()) in
  let _ = F.subscribe f (fun e -> got := e :: !got) in
  List.iter (F.publish f) [ 1; 2; 3; 4 ];
  List.rev !got = [ 1; 2; 3; 4 ] && F.is_quiet f

let%test "a fence waits for what came before it, and not for what comes after" =
  let f = F.create () in
  let order = ref [] in
  let _ =
    F.subscribe f (fun e ->
        order := e :: !order;
        (* there is always more *)
        if e < 5 then F.enqueue f (e + 1);
        if e = 2 then F.on_drained f (fun () -> order := 100 :: !order))
  in
  F.publish f 1;
  List.rev !order = [ 1; 2; 3; 100; 4; 5 ]

let%test "who comes later hears nothing of what happened before" =
  let f = F.create () in
  let got = ref [] in
  F.enqueue f 1;
  let _ = F.subscribe f (fun e -> got := e :: !got) in
  F.enqueue f 2;
  F.pump f;
  !got = [ 2 ]

let%test "what a slow one holds up is forgotten if it becomes too much" =
  let f = F.create () in
  let got = ref [] in
  let add = F.enqueue_or f ~most:3 ~instead:100 in
  let _ =
    F.subscribe f (fun e ->
        got := e :: !got;
        if e = 1 then begin
          List.iter add [ 2; 3 ];
          F.on_drained f (fun () -> got := 1000 :: !got);
          List.iter add [ 4; 5; 6 ]
        end)
  in
  (* nobody holds up anybody yet *)
  List.iter add [ -4; -3; -2; -1; 1 ];
  F.pump f;
  List.rev !got = [ -4; -3; -2; -1; 1; 100; 1000; 6 ]

let () = exit (Hunt_unit.run ())
