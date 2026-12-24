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
let publish t e = enqueue t e; pump t

let on_drained t f =
  let now = locked t (fun () -> t.told = t.enqueued || (Queue.add (t.enqueued, f) t.fences; false)) in
  if now then f ()
