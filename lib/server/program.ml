type t = {
  arguments : Bson.t;
  log : string -> (int * string list) option;
  rotate_log : unit -> unit;
  finish : unit -> unit;
}
