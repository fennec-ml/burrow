type t = { name : string; election : Bson.t; began : float; mutable configuration : Configuration.t option }

(* A set of one has an election each time it begins, and the number of each is higher than that of the one before. *)
let make ?host ?(begun = true) name =
  let began = Unix.gettimeofday () in
  { name; began; election = Object_id (Printf.sprintf "7fffffff%016x" (int_of_float began));
    configuration = (if begun then Some (Configuration.usual ?host name) else None) }

let term = 1
let host t ~reached = match t.configuration with Some c -> Configuration.host c ~reached | None -> reached
let version t = Option.fold ~none:1 ~some:Configuration.version t.configuration
