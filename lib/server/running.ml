open Query

type t = {
  id : int;
  since : float;
  mutable deadline : float;
  takes_long : t -> unit;
  mutable long : bool; (* it was told *)
  ended : (int * string) Eio.Promise.t;
  end_it : (int * string) Eio.Promise.u;
  mutable also : unit -> unit;
  mutable steps : int; (* until the next look at the clock *)
  mutable stride : int; (* how many there were to be since the last one *)
  mutable looked : float;
  mutable rested : float; (* when others could last go on *)
  mutable waited : float;
  memory : int;
  mutable heap : int; (* as large as it was at the last minor collection that was seen, or -1 in its first turn *)
  mutable collection : int; (* which one that was *)
  mutable own : int; (* what its turns have allocated since then *)
  mutable allocated : int; (* by this domain, when its turn began *)
  mutable grown : int; (* what all of its turns have added to the heap *)
  mutable held : int; (* what queries of this domain held outside of it when its turn began *)
  mutable outside : int; (* what its own turns have added to that *)
  mutable over : bool;
  mutable works : bool; (* and does not wait *)
}

let numbers = Atomic.make 1
let begun () = Atomic.get numbers

let at_work = Atomic.make 0
let is_one_at_work () = Atomic.get at_work > 0

let works t now =
  if t.works <> now then begin
    t.works <- now;
    if now then Atomic.incr at_work else Atomic.decr at_work
  end

let start ?(takes_long = ignore) ?(memory = max_int) () =
  Pace.turns := 16;
  let now = Unix.gettimeofday () and ended, end_it = Eio.Promise.create () in
  { id = Atomic.fetch_and_add numbers 1; since = now; deadline = infinity; takes_long; long = false; ended; end_it; also = ignore; steps = 4; stride = 4;
    looked = now; rested = now; waited = 0.; memory; heap = -1; collection = -1; own = 0; allocated = 0; grown = 0; held = Burrow.Store.held (); outside = 0;
    over = false; works = false }

let limit t seconds = t.deadline <- Float.min t.deadline (t.since +. seconds)

let id t = t.id
let since t = t.since
let worked t = Unix.gettimeofday () -. t.since -. t.waited
let deadline t = t.deadline
let grown t = t.grown
let late () = Refused.refuse 50 "operation exceeded time limit"
let end_ t code why = ignore (Eio.Promise.try_resolve t.end_it (code, why))
let end_with (code, why) = Refused.refuse code "%s" why

let check_at t now =
  if not t.over then begin
    if now > t.deadline then late ();
    Option.iter end_with (Eio.Promise.peek t.ended)
  end

let check t = check_at t (if t.deadline = infinity then 0. else Unix.gettimeofday ())

let work t f =
  works t true;
  Fun.protect (fun () -> check t; f ()) ~finally:(fun () -> t.over <- true; works t false)

let also t f = t.also <- f

(* After two milliseconds others go on, or this does so elsewhere. *)
let turn = 0.002

let announce t = if not t.long then begin t.long <- true; t.takes_long t end

let word = Sys.word_size / 8
let allocated () = let _, _, words = Gc.counters () in int_of_float words * word

(* What its turns add to the heap and nobody takes away again is what it holds, more or less. OCaml knows how large the heap is since the last minor
   collection, and that can be hundreds of megabytes ago, for what is large is not allocated where that would have to make room. So what was added since the one
   before is this command's as far as it has allocated so much: the rest is that of others, who had turns of their own or are in other domains. *)
let see_heap t ~others =
  let now = Gc.quick_stat () in
  if now.minor_collections <> t.collection then begin
    let heap = now.heap_words * word in
    let added = min (heap - t.heap) t.own in
    if t.heap >= 0 then t.grown <- max 0 (t.grown + if others then max 0 added else added);
    t.heap <- heap;
    t.collection <- now.minor_collections;
    t.own <- 0
  end

(* what a sort or a group collects in C is not in the heap *)
let holds t = t.grown + t.outside + Burrow.Store.held () - t.held

(* Once it could hold half of what it may, it is seen in each turn what that has added, and nothing of others is taken for its own. *)
let weigh t =
  if t.heap >= 0 then t.own <- t.own + allocated () - t.allocated;
  if holds t + t.own > t.memory / 2 then Gc.minor ();
  see_heap t ~others:false;
  if holds t > t.memory then end_ t 146 (Printf.sprintf "the command would use more than %d MB of memory" (t.memory / 1024 / 1024))

(* What others take while this one waits is theirs, and each domain counts for itself. The function that this gives is to be called where it goes on. *)
let let_others t =
  let held = Burrow.Store.held () - t.held and here = allocated () - t.allocated in
  fun () -> t.held <- Burrow.Store.held () - held; t.allocated <- allocated () - here

let make_room t =
  announce t;
  weigh t;
  t.outside <- max 0 (t.outside + Burrow.Store.held () - t.held);
  let turns = !Pace.turns in
  if not (Burrow.Elsewhere.go ~leave:(fun () -> let_others t) ()) then Eio.Fiber.yield ();
  Pace.turns := turns;
  see_heap t ~others:true;
  t.allocated <- allocated ();
  t.held <- Burrow.Store.held ();
  t.rested <- Unix.gettimeofday ();
  t.looked <- t.rested;
  check_at t t.rested

(* the clock is looked at every tenth of a millisecond or two, however long a step is, or a turn of a loop within one *)
let rec fewer turns took = if turns > 1 && took > 0.0004 then fewer (turns / 2) (took /. 2.) else turns
let adapt took = Pace.turns := if took < 0.0001 then min 256 (2 * !Pace.turns) else fewer !Pace.turns took

let holds_too_much t = holds t > t.memory

let look t =
  let now = Unix.gettimeofday () in
  adapt (now -. t.looked);
  t.looked <- now;
  check_at t now;
  if not t.over then t.also ();
  if now -. t.rested > turn || holds_too_much t then make_room t

let look_and_adapt t =
  let before = t.looked in
  let took = Unix.gettimeofday () -. before in
  if took < 0.0001 then t.stride <- min 256 (2 * t.stride)
  else if took > 0.0004 then t.stride <- max 1 (int_of_float (float_of_int t.stride *. 0.0002 /. took));
  t.steps <- t.stride;
  look t

(* The clock can wait for some steps, but several threads can collect very much in one of them. *)
let step t =
  t.steps <- t.steps - 1;
  if t.steps <= 0 || holds_too_much t then look_and_adapt t

(* What is waited for and the reason to wait no longer can come in the same moment. If both raised there would be two errors at once. *)

let in_turn t f =
  let go_on = let_others t in
  let begin_ () = go_on (); check t in
  if t.deadline = infinity then f begin_
  else begin
    let turn = ref `Awaited in
    let come () = if !turn = `Missed then late (); turn := `Come; begin_ () in
    let watch () =
      Eio_unix.sleep (Float.max 0. (t.deadline -. Unix.gettimeofday ()));
      if !turn = `Come then Eio.Fiber.await_cancel ();
      turn := `Missed;
      None
    in
    match Eio.Fiber.first (fun () -> Some (f come)) watch with Some v -> v | None -> late ()
  end

let waiting t f =
  announce t;
  let began = Unix.gettimeofday () and go_on = let_others t and worked = t.works in
  works t false;
  Fun.protect
    (fun () -> match Eio.Fiber.first (fun () -> Ok (f ())) (fun () -> Error (Eio.Promise.await t.ended)) with Ok v -> v | Error why -> end_with why)
    ~finally:(fun () -> works t worked; go_on (); t.waited <- t.waited +. Unix.gettimeofday () -. began)
