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
}

let numbers = Atomic.make 1

let start ?(takes_long = ignore) () =
  let now = Unix.gettimeofday () and ended, end_it = Eio.Promise.create () in
  { id = Atomic.fetch_and_add numbers 1; since = now; deadline = infinity; takes_long; long = false; ended; end_it; also = ignore; steps = 16; stride = 16;
    looked = now; rested = now; waited = 0. }

let limit t seconds = t.deadline <- Float.min t.deadline (t.since +. seconds)

let id t = t.id
let since t = t.since
let worked t = Unix.gettimeofday () -. t.since -. t.waited
let deadline t = t.deadline
let late () = Refused.refuse 50 "operation exceeded time limit"
let end_ t code why = ignore (Eio.Promise.try_resolve t.end_it (code, why))
let end_with (code, why) = Refused.refuse code "%s" why

let check_at t now =
  if now > t.deadline then late ();
  Option.iter end_with (Eio.Promise.peek t.ended)

let also t f = t.also <- f
let check t = check_at t (if t.deadline = infinity then 0. else Unix.gettimeofday ())

(* Others go on after two milliseconds. *)
let turn = 0.002

let announce t = if not t.long then begin t.long <- true; t.takes_long t end

(* The clock is looked at every tenth of a millisecond or two, however long a step is. *)
let look t =
  let now = Unix.gettimeofday () in
  let took = now -. t.looked in
  if took < 0.0001 then t.stride <- min 256 (2 * t.stride) else if took > 0.0004 then t.stride <- max 1 (t.stride / 2);
  t.steps <- t.stride;
  t.looked <- now;
  check_at t now;
  t.also ();
  if now -. t.rested > turn then begin
    announce t;
    Eio.Fiber.yield ();
    t.rested <- Unix.gettimeofday ();
    t.looked <- t.rested
  end

let step t =
  t.steps <- t.steps - 1;
  if t.steps <= 0 then look t

let in_turn t f =
  if t.deadline = infinity then f (fun () -> check t)
  else begin
    let turn = ref `Awaited in
    let come () = if !turn = `Missed then late (); turn := `Come; check t in
    let watch () =
      Eio_unix.sleep (Float.max 0. (t.deadline -. Unix.gettimeofday ()));
      if !turn = `Come then Eio.Fiber.await_cancel ();
      turn := `Missed;
      late ()
    in
    Eio.Fiber.first (fun () -> f come) watch
  end

let waiting t f =
  announce t;
  let began = Unix.gettimeofday () in
  Fun.protect
    (fun () -> Eio.Fiber.first f (fun () -> end_with (Eio.Promise.await t.ended)))
    ~finally:(fun () -> t.waited <- t.waited +. Unix.gettimeofday () -. began)
