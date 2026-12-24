(** What can be changed while a server runs, with [setParameter] and [profile]; {!Parameters} has the names for it. *)

type t = {
  mutable log_level : int;  (** from 1 on, every command is told as if it was slow *)
  mutable quiet : bool;  (** connections that come and go are not told *)
  mutable slow_ms : int option;  (** commands that take longer are told as {!Event.Slow}, and none if there is no such time *)
  mutable sample_rate : float;  (** how many of them, from 0 to 1 *)
  mutable transaction_seconds : int;  (** a transaction that is open longer is aborted *)
  mutable lock_ms : int;  (** how long a transaction of MongoDB waits for a lock; here there are none *)
  mutable cursor_ms : int;  (** a cursor that nobody uses for longer is closed *)
  mutable expire_seconds : int;  (** how often documents that have expired are removed; the engine does it every minute by itself *)
  mutable sha1_rounds : int;
  mutable sha256_rounds : int;  (** of the credentials that are made from now on *)
  mutable localhost_exception : bool;  (** while there is no user, whoever is at this machine can make the first one *)
  mutable needs_version : bool;  (** commands without an [apiVersion] are refused *)
  mutable command_memory : int;  (** the bytes that one command may make this process grow by *)
  transaction_memory : int;  (** the bytes that all open transactions together may take for what they have written *)
  changed : Eio.Condition.t;  (** what waits for a time that is set here begins to wait anew *)
}

val usual_expire_seconds : int

val usual_slow_ms : int

val is_slow : t -> float -> bool
(** Whether so many seconds are many. *)

val is_in_sample : t -> bool
(** Whether one of the slow ones is among those that count, as chance has it. *)

val is_told : t -> slow:bool -> bool
(** Whether the one who opened the endpoint hears of such a command. *)

val usual : ?slow_ms:int -> ?command_memory:int -> memory:int -> unit -> t
(** As MongoDB has them where a process may have so many bytes of memory. It has no limit for a whole command, but one for each part of it; here that is
    1 GB, or half of the memory if that is less. *)
