(** What only the program around a server knows and can do, and what a client may ask of a server that stands alone:
    [getCmdLineOpts], [getLog], [logRotate] and [shutdown].

    {[
      { Program.arguments = Bson.doc [ ("argv", argv); ("parsed", parsed) ]; log = Log.recent log;
        rotate_log = (fun () -> Log.rotate log); finish = (fun () -> Eio.Promise.resolve ended ()) }
    ]}

    The databases are its own as well: the files of one that is dropped are deleted. A program that has other things to do than
    to be a server does not give this, and is not ended by a client. *)

type t = {
  arguments : Bson.t;  (** [{argv, parsed}] *)
  log : string -> (int * string list) option;  (** by its name, how many lines it has had and the last of them *)
  rotate_log : unit -> unit;  (** may fail with [Sys_error] or [Unix_error] *)
  finish : unit -> unit;  (** returns at once, and the end comes soon *)
}
