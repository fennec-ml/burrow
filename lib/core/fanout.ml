type 'e sub = {
  tell : 'e -> unit;
  mutable kept : 'e list option; (* newest first, until it is ready *)
  mutable over : bool;
}

type 'e t = {
  lock : Mutex.t;
  mutable subs : 'e sub list; (* replaced, never changed *)
  waiting : 'e Queue.t;
  mutable telling : bool; (* one fiber at a time, which keeps the order *)
  mutable enqueued : int;
  mutable told : int;
  fences : (int * (unit -> unit)) Queue.t;
}

let create () =
  { lock = Mutex.create (); subs = []; waiting = Queue.create (); telling = false; enqueued = 0; told = 0; fences = Queue.create () }

let locked t f = Mutex.protect t.lock f

(* one that fails is not the fault of the others *)
let contained f x = try f x with (Stack_overflow | Out_of_memory) as e -> raise e | _ -> ()

let subscribe t ~ready tell =
  let sub = { tell; kept = (if ready then None else Some []); over = false } in
  locked t (fun () -> t.subs <- t.subs @ [ sub ]);
  sub

let unsubscribe t sub =
  locked t (fun () ->
      sub.over <- true;
      sub.kept <- None;
      t.subs <- List.filter (fun s -> s != sub) t.subs)

let count t = List.length t.subs

let rec ready t sub =
  let events =
    locked t (fun () ->
        let events = Option.value ~default:[] sub.kept in
        (* more can come while it is told of these *)
        sub.kept <- (if List.is_empty events then None else Some []);
        List.rev events)
  in
  if not (List.is_empty events) then begin
    List.iter (contained (fun e -> if not sub.over then sub.tell e)) events;
    ready t sub
  end

let enqueue t e = locked t (fun () -> t.enqueued <- t.enqueued + 1; Queue.add e t.waiting)

let due t = if Queue.is_empty t.fences || fst (Queue.peek t.fences) > t.told then None else Some (snd (Queue.pop t.fences))

let rec go_on t =
  match
    locked t (fun () ->
        match due t with
        | Some fence -> `Open fence
        | None -> (
          match Queue.take_opt t.waiting with
          | None -> t.telling <- false; `Done
          | Some e ->
            let now, later = List.partition (fun s -> Option.is_none s.kept) t.subs in
            List.iter (fun s -> s.kept <- Option.map (List.cons e) s.kept) later;
            `Tell (e, now)))
  with
  | `Done -> ()
  | `Open fence -> contained fence (); go_on t
  | `Tell (e, subs) ->
    List.iter (fun s -> if not s.over then contained s.tell e) subs;
    locked t (fun () -> t.told <- t.told + 1);
    go_on t

let pump t = if locked t (fun () -> (not t.telling) && (t.telling <- true; true)) then go_on t
let publish t e = enqueue t e; pump t

let on_drained t f =
  let now = locked t (fun () -> t.told = t.enqueued || (Queue.add (t.enqueued, f) t.fences; false)) in
  if now then f ()
