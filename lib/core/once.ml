type 'a state = Made of 'a | To_make of (unit -> 'a)
type 'a t = 'a state Atomic.t

let make f = Atomic.make (To_make f)
let get t = match Atomic.get t with Made v -> v | To_make f -> let v = f () in Atomic.set t (Made v); v

(* whoever makes it waits until all of them are about to ask, and a little longer *)
let%fixture asked_by_four first =
  let there = Atomic.make 0 in
  let wait () = while Atomic.get there < 4 do Domain.cpu_relax () done; for _ = 1 to 100_000 do Domain.cpu_relax () done in
  let it = make (fun () -> wait (); first ()) in
  List.map Domain.join (List.init 4 (fun _ -> Domain.spawn (fun () -> Atomic.incr there; get it)))

let%test "each gets it, whoever makes it" = asked_by_four (fun () -> "it") = List.init 4 (fun _ -> "it")

let%test "and then it is made no more" =
  let made = ref 0 in
  let it = make (fun () -> incr made; !made) in
  get it = 1 && get it = 1
