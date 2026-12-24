type ('place, 'part, 'result) member = { places : 'place list; part : 'part; turn : ('place, 'part, 'result) turn Eio.Promise.u }
and ('place, 'part, 'result) turn = Lead of ('place, 'part, 'result) member list | Over of ('result, exn) result

type ('place, 'part, 'result) t = {
  guard : Mutex.t;
  mutable busy : 'place list;
  mutable waiting : ('place, 'part, 'result) member list; (* the last one first *)
}

let none () = { guard = Mutex.create (); busy = []; waiting = [] }
let places members = List.concat_map (fun m -> m.places) members
let without some all = List.filter (fun it -> not (List.memq it some)) all
let enter t members = t.busy <- places members @ t.busy

(* Nobody goes past one who came [before] him and needs the same. Otherwise one who needs several places could wait for ever. *)
let has_to_wait t ~before m =
  let is_in places = List.exists (fun place -> List.memq place places) m.places in
  is_in t.busy || List.exists (fun other -> is_in other.places) before

(* With [again], who had gone with somebody who has given up. *)
let leave t members ~again =
  Mutex.protect t.guard (fun () ->
      t.busy <- without (places members) t.busy;
      let one (still, next) m = if has_to_wait t ~before:still m then (m :: still, next) else (still, m :: next) in
      let still, next = List.fold_left one ([], []) (again @ List.rev t.waiting) in
      let next = List.rev next in
      t.waiting <- still;
      enter t next;
      match next with [] -> () | first :: _ -> Eio.Promise.resolve first.turn (Lead next))

(* The first one does it for all. *)
let lead t members f =
  let here = ref true and others = List.tl members in
  let leave ?(again = []) () = if !here then begin here := false; leave t members ~again end in
  let tell results = List.iter2 (fun m result -> Eio.Promise.resolve m.turn (Over result)) others results in
  match f (List.map (fun m -> m.part) members) ~leave:(fun () -> leave ()) with
  | results -> leave (); tell (List.tl results); List.hd results
  | exception e -> if !here then leave ~again:others () else tell (List.map (fun _ -> Error e) others); Error e

let go t places part f =
  let promise, turn = Eio.Promise.create () in
  let me = { places; part; turn } in
  let begin_ () = let waits = has_to_wait t ~before:t.waiting me in if waits then t.waiting <- me :: t.waiting else enter t [ me ]; waits in
  let withdraw () = let waited = List.memq me t.waiting in t.waiting <- without [ me ] t.waiting; waited in
  let on = function Lead members -> lead t members f | Over result -> result in
  let wait () =
    match Waiting.await promise with
    | turn -> on turn
    (* once somebody has begun with it, it is known soon *)
    | exception e -> if Mutex.protect t.guard withdraw then Error e else on (Eio.Cancel.protect (fun () -> Waiting.await promise))
  in
  match if Mutex.protect t.guard begin_ then wait () else lead t [ me ] f with Ok v -> v | Error e -> raise e
