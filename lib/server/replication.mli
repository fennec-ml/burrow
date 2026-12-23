(** The log of a database on another machine, for a {!Burrow.Replica} here.

    {[
      let source = Client.connect ~sw ~net ~login address in
      while true do
        if Replica.step replica ~pull:(Replication.pull source ~db:"shop" ()) = 0 then Eio.Time.sleep clock 1.
      done
    ]} *)

val pull : Client.t -> db:string -> ?limit:int -> unit -> after:int -> Burrow.Oplog.entry list option
(** What was written there behind the entry with this number, or [None] if the log does not go back so far any more. *)
