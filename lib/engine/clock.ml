type time = int

let bits = 30
let most = (1 lsl bits) - 1
let none = 0
let make seconds number = (seconds lsl bits) lor min number most
let parts time = (time lsr bits, time land most)
let timestamp time = let t, i = parts time in Bson.Timestamp { t; i }
let milliseconds time = let seconds, number = parts time in Int64.of_int ((seconds * 1000) + min 999 (number / 1_000_000))

let of_seconds s = let whole = int_of_float s in make whole (int_of_float ((s -. float_of_int whole) *. 1e9))
let read () = of_seconds (Unix.gettimeofday ())

(* as many as a [Timestamp] has room for *)
let most_seconds = 4294967295.

let shift time by =
  let seconds, number = parts time in
  of_seconds (Float.min most_seconds (Float.max 0. (float_of_int seconds +. (float_of_int number /. 1e9) +. by)))

let last = Atomic.make none

(* the clock can still show the same when something is written next *)
let now () = max (Atomic.get last) (read () - 1)

let rec take many ~after =
  let seen = Atomic.get last in
  let given = max (read ()) (max 1 many + max seen after) in
  if Atomic.compare_and_set last seen given then given else take many ~after

let next ~after = take 1 ~after

let%test_unit "times go on, whatever the clock says" =
  let before = now () in
  let a = next ~after:none in
  let ahead = shift a 1000. in
  Hunt_unit.check "each is greater" (a > before && next ~after:none > a && next ~after:ahead = ahead + 1);
  Hunt_unit.check "also when the clock is behind" (next ~after:none = ahead + 2 && now () = ahead + 2);
  Hunt_unit.check "many at once" (take 100 ~after:none = ahead + 102 && next ~after:none = ahead + 103);
  Hunt_unit.check "a second has 2 to the 30 of them" (parts (make 5 7) = (5, 7) && make 6 0 = make 5 max_int + 1);
  Hunt_unit.check "as a date" (milliseconds (make 5 7_000_000) = 5007L)
