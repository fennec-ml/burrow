let in_fiber () = match Eio.Fiber.check () with () -> true | exception Effect.Unhandled _ -> false
let aside f = if in_fiber () then Eio_unix.run_in_systhread f else f ()

let for_ seconds = if in_fiber () then Eio_unix.sleep seconds else Unix.sleepf seconds
let a_moment () = for_ 0.0002

let rec await promise =
  match Eio.Promise.await promise with
  | result -> result
  | exception Effect.Unhandled _ -> if not (Eio.Promise.is_resolved promise) then a_moment (); await promise
