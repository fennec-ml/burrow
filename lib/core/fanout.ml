type 'e sub = { after : int; tell : 'e -> unit; mutable over : bool }

type 'e t = {
  lock : Mutex.t;
  subs : 'e sub list Atomic.t; (* replaced, never changed, and also read without the lock *)
  waiting : (int * 'e Seq.t) Queue.t;
  mutable telling : bool; (* one fiber at a time, which keeps the order *)
  mutable enqueued : int; (* the number of the last event *)
  mutable told : int; (* and of the last one that all have been told *)
  fences : (int * (unit -> unit)) Queue.t;
}

let create () =
  { lock = Mutex.create (); subs = Atomic.make []; waiting = Queue.create (); telling = false; enqueued = 0; told = 0; fences = Queue.create () }

let locked t f = Mutex.protect t.lock f

let subscribe t tell =
  locked t (fun () ->
      let sub = { after = t.enqueued; tell = Hearer.contained tell; over = false } in
      Atomic.set t.subs (Atomic.get t.subs @ [ sub ]);
      sub)

let unsubscribe t sub =
  sub.over <- true;
  locked t (fun () -> Atomic.set t.subs (List.filter (( != ) sub) (Atomic.get t.subs)))

let count t = List.length (Atomic.get t.subs)
let waiting t = locked t (fun () -> Queue.length t.waiting)
let is_quiet t = locked t (fun () -> t.told = t.enqueued)

let add t events =
  t.enqueued <- t.enqueued + 1;
  Queue.add (t.enqueued, events) t.waiting

let enqueue_all t events = locked t (fun () -> add t events)
let enqueue t e = enqueue_all t (Seq.return e)

let enqueue_or t ~most ~instead e =
  locked t (fun () ->
      let too_many = t.telling && Queue.length t.waiting >= most in
      if too_many then Queue.clear t.waiting;
      add t (Seq.return (if too_many then instead else e)))

let[@tail_mod_cons] rec opened t =
  match Queue.peek_opt t.fences with
  | Some (number, fence) when number <= t.told -> ignore (Queue.pop t.fences); fence :: opened t
  | _ -> []

let rec go_on t =
  match locked t (fun () -> t.telling <- not (Queue.is_empty t.waiting); (Queue.take_opt t.waiting, Atomic.get t.subs)) with
  | None, _ -> ()
  | Some (number, events), subs ->
    let tell e = List.iter (fun sub -> if number > sub.after && not sub.over then sub.tell e) subs in
    Hearer.contained (Seq.iter tell) events;
    let opened = locked t (fun () -> t.told <- number; opened t) in
    List.iter (fun fence -> Hearer.contained fence ()) opened;
    go_on t

let pump t = if locked t (fun () -> (not t.telling) && (t.telling <- true; true)) then go_on t

let%test "who comes later hears nothing of what happened before" =
  let f = create () in
  let got = ref [] in
  enqueue f 1;
  let _ = subscribe f (fun e -> got := e :: !got) in
  enqueue f 2;
  pump f;
  !got = [ 2 ]

let publish t e = enqueue t e; pump t

let%test "events deliver in publish order; a dead sub is skipped" =
  let f = create () in
  let got = ref [] in
  let s1 = subscribe f (fun e -> got := e :: !got) in
  let s2 = subscribe f (fun _ -> ()) in
  publish f 1;
  publish f 2;
  unsubscribe f s2;
  publish f 3;
  unsubscribe f s1;
  publish f 4;
  (* delivered only while alive, in order *)
  List.rev !got = [ 1; 2; 3 ] && count f = 0

let%test "a re-entrant publish from inside a delivery is delivered after, not lost (single drainer)" =
  let f = create () in
  let got = ref [] in
  let fired = ref false in
  let _ =
    subscribe f (fun e ->
        got := e :: !got;
        if not !fired then begin
          fired := true;
          publish f 99 (* re-entrant: we ARE the drainer; this enqueues and is drained next *)
        end)
  in
  publish f 1;
  List.rev !got = [ 1; 99 ]

let%test "whatever one of them raises, all are told of what comes" =
  let f = create () in
  let got = ref [] in
  let _ = subscribe f (function 1 -> raise Out_of_memory | 2 -> raise Stack_overflow | 3 -> failwith "three" | _ -> ()) in
  let _ = subscribe f (fun e -> got := e :: !got) in
  List.iter (publish f) [ 1; 2; 3; 4 ];
  List.rev !got = [ 1; 2; 3; 4 ] && is_quiet f

let on_drained t f =
  let now = locked t (fun () -> t.told = t.enqueued || (Queue.add (t.enqueued, f) t.fences; false)) in
  if now then f ()

let%test "on_drained fires immediately when idle, and only AFTER the drain when busy" =
  let f = create () in
  let order = ref [] in
  let _ = subscribe f (fun e -> order := ("ev" ^ string_of_int e) :: !order) in
  (* idle → immediate *)
  on_drained f (fun () -> order := "idle" :: !order);
  let idle_now = !order = [ "idle" ] in
  (* enqueue without pumping (a producer mid-commit), register the fence, then pump: the fence must
     fire after the delivery, not before *)
  enqueue f 1;
  on_drained f (fun () -> order := "drained" :: !order);
  let deferred = !order = [ "idle" ] in
  pump f;
  idle_now && deferred && List.rev !order = [ "idle"; "ev1"; "drained" ]

let%test "a fence waits for what came before it, and not for what comes after" =
  let f = create () in
  let order = ref [] in
  let _ =
    subscribe f (fun e ->
        order := e :: !order;
        (* there is always more *)
        if e < 5 then enqueue f (e + 1);
        if e = 2 then on_drained f (fun () -> order := 100 :: !order))
  in
  publish f 1;
  List.rev !order = [ 1; 2; 3; 100; 4; 5 ]

let%test "what a slow one holds up is forgotten if it becomes too much" =
  let f = create () in
  let got = ref [] in
  let add = enqueue_or f ~most:3 ~instead:100 in
  let _ =
    subscribe f (fun e ->
        got := e :: !got;
        if e = 1 then begin
          List.iter add [ 2; 3 ];
          on_drained f (fun () -> got := 1000 :: !got);
          List.iter add [ 4; 5; 6 ]
        end)
  in
  (* nobody holds up anybody yet *)
  List.iter add [ -4; -3; -2; -1; 1 ];
  pump f;
  List.rev !got = [ -4; -3; -2; -1; 1; 100; 1000; 6 ]
