(** What happens at the port that someone may want to know of.

    {[
      let on_event (event : Burrow_server.Event.t) =
        match event.what with
        | Login_failed | Denied _ | Failed _ | Broken _ -> Format.eprintf "%a@." Burrow_server.Event.pp event
        | Slow { db; command; seconds; plan = Some "COLLSCAN"; _ } -> Format.eprintf "%s in %s took %.1f s without an index@." command db seconds
        | _ -> ()
    ]} *)

type what =
  | Came
  | Turned_away  (** for there are as many as there may be *)
  | Says of Bson.t  (** which program it is, by the driver's word *)
  | Logged_in
  | Login_failed
  | Denied of { command : string; db : string }
  | Slow of {
      command : string;
      db : string;
      seconds : float;
      asked : Bson.t;  (** all of it, but for a password *)
      origin : Bson.t option;  (** the command whose results it goes on to read *)
      plan : string option;  (** what it read, as ["IXSCAN { age: 1 }"], or ["COLLSCAN"] if there was no index for it *)
      keys : int;
      documents : int;  (** how many entries of indexes and documents it had to look at *)
      returned : int option;
      error : (int * string) option;  (** if it was refused in the end *)
    }
  | Unfit of { ns : string; document : Bson.t; why : Bson.t;  (** the [errInfo] of an error 121 *) taken : bool  (** nevertheless *) }
      (** a document does not fit the rules of its collection, whose validationAction is [warn] or [errorAndLog] *)
  | Failed of { command : string; db : string; error : exn }  (** not refused but gone wrong, which is a mistake in here *)
  | Broken of exn  (** a connection that did not end as it should *)
  | Unusable of { db : string; why : string }  (** when the server starts: a database that cannot be opened *)
  | Configured of { first : bool;  (** the replica set begins *) configuration : Bson.t }
  | Went

type t = {
  at : float;
  connection : int;  (** its number, which no other one has *)
  peer : string;
  user : string option;  (** as ["ada@admin"]; after a failed login the one that was tried *)
  what : what;
}

val pp : Format.formatter -> t -> unit
