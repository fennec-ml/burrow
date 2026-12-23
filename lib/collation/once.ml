type 'a t = { made : 'a option Atomic.t; lock : Mutex.t; make : unit -> 'a }

let make make = { made = Atomic.make None; lock = Mutex.create (); make }

let get t =
  match Atomic.get t.made with
  | Some x -> x
  | None ->
    Mutex.protect t.lock (fun () ->
        match Atomic.get t.made with
        | Some x -> x
        | None ->
          let x = t.make () in
          Atomic.set t.made (Some x);
          x)
