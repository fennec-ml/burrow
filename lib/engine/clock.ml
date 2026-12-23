type time = int * int

let last = Atomic.make (0, 0)
let second () = int_of_float (Unix.gettimeofday ())
let most = 0xFFFFFFFF
let now () = max (Atomic.get last) (second (), 0)

(* The clock of the system may be set back. This one then goes on counting in the second where it is. *)
let rec next ~after =
  let seen = Atomic.get last and now = second () in
  let seconds, i = max seen after in
  let given = if now > seconds then (now, 1) else if i < most then (seconds, i + 1) else (seconds + 1, 1) in
  if Atomic.compare_and_set last seen given then given else next ~after
