type t = { store : Store.t; txn : [ `R ] Store.txn; lock : Mutex.t; users : int Atomic.t; over : unit -> unit }

let take ?wait ?(over = ignore) store = { store; txn = Store.begin_read ?wait store; lock = Mutex.create (); users = Atomic.make 1; over }
let share t = Atomic.incr t.users; t

let rec share_if_used t =
  let users = Atomic.get t.users in
  if users = 0 then None else if Atomic.compare_and_set t.users users (users + 1) then Some t else share_if_used t

let release t = if Atomic.fetch_and_add t.users (-1) = 1 then begin Store.end_read t.store t.txn; t.over () end
let id t = Store.id t.txn
let read t f = Mutex.protect t.lock (fun () -> Store.go_on t.store t.txn f)

let between ~was:(was, its) ~now:(now, table) =
  let both f = read was (fun a -> read now (fun b -> f a b)) in
  let document raw = match Raw.decode raw with doc -> Some doc | exception Codec.Malformed _ -> None in
  let decoded (a, b) = match (Option.bind a document, Option.bind b document) with None, None -> None | change -> Some change in
  let rec go changes () =
    match both (fun _ _ -> match Between.next changes with [] -> None | some -> Some (List.filter_map decoded some)) with
    | None | (exception Store.Damaged) -> Seq.Nil
    | Some some -> Seq.Cons (some, go changes)
  in
  Option.map go (both (fun a b -> Store.between ~was:(a, its) ~now:(b, table)))
