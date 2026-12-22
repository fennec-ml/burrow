(** The log of a database on another machine, for a {!Burrow.Replica} here.

    {[
      let source = Client.connect ~sw ~net ~login address in
      while true do
        if Replica.step replica ~pull:(Replication.pull source ~db:"shop") = 0 then Eio.Time.sleep clock 1.
      done
    ]} *)

val pull : Client.t -> db:string -> ?limit:int -> from_lsn:int64 -> unit -> Burrow.Oplog.entry list

(** What the source still has. *)
type range = { floor : int64; last : int64 }

val range : Client.t -> db:string -> range
(** For {!Burrow.Replica.too_stale} and {!Burrow.Replica.lag}. *)
