(** Who may give which command: what each one needs, by its name, as MongoDB asks for it.

    A command that has no rule here is refused to everybody, where anybody has to log in at all. *)

type rule =
  | Free  (** for everybody, also before they have logged in *)
  | Logged_in  (** for everybody who has *)
  | Needs of (Ask.t -> Need.t list)  (** all of them *)

val rules : (string * rule) list
(** By the names of the commands in {!Commands}. *)

exception Denied

val check_login : Server.t -> Peer.t -> name:string -> unit
(** @raise Query.Refused.Refused (13) for who has to log in first *)

val check : Ask.t -> name:string -> unit
(** @raise Denied for who may not do that *)
