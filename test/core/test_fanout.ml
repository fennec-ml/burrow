open Burrow_core
module F = Fanout

let%test "events deliver in publish order; a dead sub is skipped" =
  let f = F.create () in
  let got = ref [] in
  let s1 = F.subscribe f ~ready:true (fun e -> got := e :: !got) in
  let s2 = F.subscribe f ~ready:true (fun _ -> ()) in
  F.publish f 1;
  F.publish f 2;
  F.unsubscribe f s2;
  F.publish f 3;
  F.unsubscribe f s1;
  F.publish f 4;
  (* delivered only while alive, in order *)
  List.rev !got = [ 1; 2; 3 ] && F.count f = 0

let%test "a buffering sub holds events (in order) until ready flushes them" =
  let f = F.create () in
  let got = ref [] in
  let s = F.subscribe f ~ready:false (fun e -> got := e :: !got) in
  F.publish f 1;
  F.publish f 2;
  let before_ready = !got = [] in
  F.ready f s;
  F.publish f 3;
  before_ready && List.rev !got = [ 1; 2; 3 ]

let%test "on_drained fires immediately when idle, and only AFTER the drain when busy" =
  let f = F.create () in
  let order = ref [] in
  let _ = F.subscribe f ~ready:true (fun e -> order := ("ev" ^ string_of_int e) :: !order) in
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
    F.subscribe f ~ready:true (fun e ->
        got := e :: !got;
        if not !fired then begin
          fired := true;
          F.publish f 99 (* re-entrant: we ARE the drainer; this enqueues and is drained next *)
        end)
  in
  F.publish f 1;
  List.rev !got = [ 1; 99 ]

let%test "a fence waits for what came before it, and not for what comes after" =
  let f = F.create () in
  let order = ref [] in
  let _ =
    F.subscribe f ~ready:true (fun e ->
        order := e :: !order;
        (* there is always more *)
        if e < 5 then F.enqueue f (e + 1);
        if e = 2 then F.on_drained f (fun () -> order := 100 :: !order))
  in
  F.publish f 1;
  List.rev !order = [ 1; 2; 3; 100; 4; 5 ]

let%test "whoever hears nothing any more is not told, even of what was kept" =
  let f = F.create () in
  let got = ref 0 in
  let s = F.subscribe f ~ready:false (fun _ -> incr got) in
  F.publish f 1;
  F.unsubscribe f s;
  F.ready f s;
  F.publish f 2;
  !got = 0

let () = exit (Hunt_unit.run ())
