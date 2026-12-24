type t = {
  mutable log_level : int;
  mutable quiet : bool;
  mutable slow_ms : int option;
  mutable sample_rate : float;
  mutable transaction_seconds : int;
  mutable lock_ms : int;
  mutable cursor_ms : int;
  mutable expire_seconds : int;
  mutable sha1_rounds : int;
  mutable sha256_rounds : int;
  mutable localhost_exception : bool;
  mutable needs_version : bool;
  mutable command_memory : int;
  transaction_memory : int;
  changed : Eio.Condition.t;
}

let usual_slow_ms = 100
let is_slow t seconds = seconds *. 1000. >= float_of_int (Option.value ~default:usual_slow_ms t.slow_ms)
let is_in_sample t = t.sample_rate >= 1. || Random.float 1. < t.sample_rate
let is_told t ~slow = t.log_level > 0 || (slow && t.slow_ms <> None)
let usual_expire_seconds = 60

(* MongoDB has half of the memory for its cache, and what is not committed has to fit into a part of that. *)
let usual ?slow_ms ?command_memory ~memory () =
  let command_memory = Option.value ~default:(min (1024 * 1024 * 1024) (memory / 2)) command_memory and transaction_memory = memory / 4 in
  { log_level = 0; quiet = false; slow_ms; sample_rate = 1.; transaction_seconds = 60; lock_ms = 5000; cursor_ms = 600_000; expire_seconds = usual_expire_seconds;
    sha1_rounds = Scram.usual Sha1; sha256_rounds = Scram.usual Sha256; localhost_exception = true; needs_version = false; command_memory;
    transaction_memory; changed = Eio.Condition.create () }
