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
  mutable heap : int; (* when its turn began, or -1 in its first one *)
  mutable allocated : int; (* the same, by this domain so far *)
  mutable held : int; (* and by its queries outside of the heap *)
  mutable grown : int; (* in all of its turns *)
  mutable over : bool;
}

let numbers = Atomic.make 1

let start ?(takes_long = ignore) ?(memory = max_int) () =
  Pace.turns := 16;
  let now = Unix.gettimeofday () and ended, end_it = Eio.Promise.create () in
  { id = Atomic.fetch_and_add numbers 1; since = now; deadline = infinity; takes_long; long = false; ended; end_it; also = ignore; steps = 4; stride = 4;
    looked = now; rested = now; waited = 0.; memory; heap = -1; allocated = 0; held = Burrow.Store.held (); grown = 0; over = false }

let limit t seconds = t.deadline <- Float.min t.deadline (t.since +. seconds)

let id t = t.id
let since t = t.since
let worked t = Unix.gettimeofday () -. t.since -. t.waited
let deadline t = t.deadline
let late () = Refused.refuse 50 "operation exceeded time limit"
let end_ t code why = ignore (Eio.Promise.try_resolve t.end_it (code, why))
let end_with (code, why) = Refused.refuse code "%s" why

let check_at t now =
  if not t.over then begin
    if now > t.deadline then late ();
    Option.iter end_with (Eio.Promise.peek t.ended)
  end

let check t = check_at t (if t.deadline = infinity then 0. else Unix.gettimeofday ())
let work t f = Fun.protect (fun () -> check t; f ()) ~finally:(fun () -> t.over <- true)
let also t f = t.also <- f

(* After two milliseconds others go on, or this does so elsewhere. *)
let turn = 0.002

let announce t = if not t.long then begin t.long <- true; t.takes_long t end

let word = Sys.word_size / 8
let heap () = (Gc.quick_stat ()).heap_words * word
let allocated () = let _, _, words = Gc.counters () in int_of_float words * word

(* What its turns add to the heap and nobody takes away again is what it holds, more or less: others allocate in turns of their own. Those in other domains
   do so at the same time, but it cannot be more than was allocated here. What a sort or a group collects in C is not in the heap. *)
let weigh t =
  let in_heap = if t.heap >= 0 then min (heap () - t.heap) (allocated () - t.allocated) else 0 in
  t.grown <- max 0 (t.grown + in_heap + Burrow.Store.held () - t.held);
  if t.grown > t.memory then end_ t 146 (Printf.sprintf "the command would use more than %d MB of memory" (t.memory / 1024 / 1024))

let make_room t =
  announce t;
  weigh t;
  let turns = !Pace.turns in
  if not (Burrow.Elsewhere.go ()) then Eio.Fiber.yield ();
  Pace.turns := turns;
  t.heap <- heap ();
  t.allocated <- allocated ();
  t.held <- Burrow.Store.held ();
  t.rested <- Unix.gettimeofday ();
  t.looked <- t.rested;
  check_at t t.rested

(* the clock is looked at every tenth of a millisecond or two, however long a step is, or a turn of a loop within one *)
let rec fewer turns took = if turns > 1 && took > 0.0004 then fewer (turns / 2) (took /. 2.) else turns
let adapt took = Pace.turns := if took < 0.0001 then min 256 (2 * !Pace.turns) else fewer !Pace.turns took

let holds_too_much t = t.grown + Burrow.Store.held () - t.held > t.memory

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

(* What others collect in C while this one waits is theirs. The function that this gives is to be called when it goes on. *)
let let_others t =
  let own = Burrow.Store.held () - t.held in
  fun () -> t.held <- Burrow.Store.held () - own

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
  let began = Unix.gettimeofday () and go_on = let_others t in
  Fun.protect
    (fun () -> match Eio.Fiber.first (fun () -> Ok (f ())) (fun () -> Error (Eio.Promise.await t.ended)) with Ok v -> v | Error why -> end_with why)
    ~finally:(fun () -> go_on (); t.waited <- t.waited +. Unix.gettimeofday () -. began)
