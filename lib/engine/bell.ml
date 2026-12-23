type t = { rung : Eio.Condition.t; times : int Atomic.t; above : t option }

let make ?above () = { rung = Eio.Condition.create (); times = Atomic.make 0; above }

let rec ring t =
  Atomic.incr t.times;
  Eio.Condition.broadcast t.rung;
  Option.iter ring t.above

let rung_since t times ~seconds =
  let again () = Eio.Condition.loop_no_mutex t.rung (fun () -> if Atomic.get t.times <> times then Some true else None) in
  if seconds < infinity then Eio.Fiber.first again (fun () -> Eio_unix.sleep seconds; false) else again ()

(* What was found must not be lost because the time is over, so nothing ends a look but its own end. *)
let wait t ~seconds look =
  let until = Unix.gettimeofday () +. seconds in
  let rec go () =
    let times = Atomic.get t.times in
    match look () with
    | None -> let left = until -. Unix.gettimeofday () in if left > 0. && rung_since t times ~seconds:left then go () else None
    | found -> found
  in
  go ()
