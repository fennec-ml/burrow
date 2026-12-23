type t = { name : string; host : string option; election : Bson.t; id : Bson.t; began : float }

(* A set of one has an election each time it begins, and the number of each is higher than that of the one before. *)
let make ?host name =
  let began = Unix.gettimeofday () in
  { name; host; began; election = Object_id (Printf.sprintf "7fffffff%016x" (int_of_float began)); id = Object_id (Query.Id.object_id ()) }

let term = 1
let host t ~reached = Option.value ~default:reached t.host
