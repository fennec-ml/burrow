let given = Atomic.make (-1)
let use n = Atomic.set given (max 0 n)

(* nobody is asked before there is much to do *)
let most () =
  match Atomic.get given with
  | -1 -> ignore (Atomic.compare_and_set given (-1) (Burrow_system.processors () - 1)); Atomic.get given
  | n -> n
