let unmistakable = "23456789ABCDEFGHJKLMNPQRSTWXYZabcdefghijkmnopqrstuvwxyz"

(* Seeded from the system, one per domain. The generator of Stdlib starts every process, and every browser tab, from the same
   seed: two of them would hand out the same ids. *)
let state = Domain.DLS.new_key (fun () -> Random.State.make_self_init ())
let default_rng n = Random.State.int (Domain.DLS.get state) n
let random () = Random.State.float (Domain.DLS.get state) 1.

let random_id ?(n = 17) ?(rng = default_rng) () =
  let len = String.length unmistakable in
  String.init n (fun _ -> unmistakable.[rng len])

(* the seconds, five random bytes of the process and three that count up *)
let machine = Domain.DLS.new_key (fun () -> (String.init 10 (fun _ -> "0123456789abcdef".[default_rng 16]), ref (default_rng 0x1000000)))

let object_id () =
  let machine, count = Domain.DLS.get machine in
  count := (!count + 1) land 0xffffff;
  let seconds = match !Calendar.now () with ms -> Int64.div ms 1000L | exception Refused.Refused _ -> Int64.of_int (default_rng 0x3fffffff) in
  Printf.sprintf "%08Lx%s%06x" (Int64.logand seconds 0xffffffffL) machine !count

let check : Bson.t -> unit = function
  | Array _ -> Refused.refuse 53 "The '_id' value cannot be of type array"
  | Regex _ -> Refused.refuse 53 "The '_id' value cannot be of type regex"
  | _ -> ()
