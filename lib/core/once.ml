type 'a state = Made of 'a | To_make of (unit -> 'a)
type 'a t = 'a state Atomic.t

let make f = Atomic.make (To_make f)
let get t = match Atomic.get t with Made v -> v | To_make f -> let v = f () in Atomic.set t (Made v); v
