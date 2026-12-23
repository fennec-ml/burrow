type t = { rung : Eio.Condition.t; above : t option }

let make ?above () = { rung = Eio.Condition.create (); above }
let rec ring t = Eio.Condition.broadcast t.rung; Option.iter ring t.above

let wait t ~seconds look =
  let enough () = if seconds < infinity then Eio_unix.sleep seconds else Eio.Fiber.await_cancel () in
  Eio.Fiber.first (fun () -> Some (Eio.Condition.loop_no_mutex t.rung look)) (fun () -> enough (); None)
