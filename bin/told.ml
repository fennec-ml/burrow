type t = { heard : Eio.Condition.t; mutable ends : bool; mutable rotates : bool; mutable by : (string * int) option; mutable at_once : unit -> unit }

let make () = { heard = Eio.Condition.create (); ends = false; rotates = false; by = None; at_once = ignore }

let finish t =
  t.ends <- true;
  Eio.Condition.broadcast t.heard

(* The system's own numbers, which OCaml has others for. *)
let ends = [ (Sys.sighup, ("Hangup", 1)); (Sys.sigint, ("Interrupt", 2)); (Sys.sigterm, ("Terminated", 15)) ]

(* A handler runs between any two steps of whatever is being done, so it only says that something is to be done. But if that does
   not come to its end, neither would this. *)
let listen t =
  let end_ (signal, ((_, number) as by)) =
    let hear _ =
      if t.ends then begin t.at_once (); Unix._exit (128 + number) end;
      t.by <- Some by;
      finish t
    in
    Sys.set_signal signal (Signal_handle hear)
  in
  List.iter end_ ends;
  Sys.set_signal Sys.sigusr1 (Signal_handle (fun _ -> t.rotates <- true; Eio.Condition.broadcast t.heard));
  Sys.set_signal Sys.sigpipe Signal_ignore

let wait t ~rotate =
  Eio.Condition.loop_no_mutex t.heard (fun () ->
      if t.rotates then begin t.rotates <- false; rotate () end;
      if t.ends then Some t.by else None)
