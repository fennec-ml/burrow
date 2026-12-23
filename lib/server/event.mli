(** What happens at the endpoint that someone may want to know of. *)

type what =
  | Logged_in
  | Login_failed
  | Denied of { command : string; db : string }
  | Slow of { command : string; db : string; seconds : float }
  | Failed of { command : string; db : string; error : exn }  (** not refused but gone wrong, which is a mistake in here *)
  | Broken of exn  (** a connection that did not end as it should *)

type t = {
  at : float;
  peer : string;
  user : string option;  (** after a failed login the one that was tried *)
  what : what;
}

val pp : Format.formatter -> t -> unit
