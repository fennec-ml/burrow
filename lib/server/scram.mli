(** SCRAM (RFC 5802 and 7677), how MongoDB's clients log in: neither side sends the password or could learn it from what is
    sent, and both prove that they know it.

    Nothing here is random or waits. The caller brings the nonces and the salt, and carries the messages. *)

exception Failed
(** Without a reason, for the other side is not to learn one. *)

type mechanism = Sha1  (** for clients that ask for it, and for users who come from an old MongoDB *) | Sha256

val mechanisms : mechanism list

val name : mechanism -> string
(** ["SCRAM-SHA-256"]. *)

type credential = { mechanism : mechanism; salt : string; iterations : int; stored_key : string; server_key : string }
(** What a server keeps of a password. It does not give the password away. *)

val usual : mechanism -> int
(** The rounds of hashing: 15000, and 10000 for SHA-1. *)

val salt_length : mechanism -> int
(** 28 bytes for SHA-256 and 16 for SHA-1. Drivers refuse any other. *)

val credential : ?mechanism:mechanism -> ?iterations:int -> ?pace:(unit -> unit) -> salt:string -> string -> credential
(** Of a password, which takes some ten milliseconds on purpose. One that is not ASCII has to be in the form that SASLprep
    gives it (NFKC), as drivers send it. For SHA-1 it is the {!old_password}.
    @param pace is called before every round, so that others can go on meanwhile *)

val old_password : user:string -> string -> string
(** What clients send for a password with SHA-1. *)

val nobody : ?mechanism:mechanism -> secret:string -> string -> credential
(** For a user that does not exist: no password fits it, and it looks the same each time, so that nobody can find out who
    exists. *)

(** {2 The server} *)

type t

val user : string -> string
(** Whom a client's first message is from. *)

val challenge : credential -> nonce:string -> string -> t * string
(** Answers the client's first message. *)

val verify : t -> string -> string
(** Answers its second one, if the password was right. *)

(** {2 The client}

    With SHA-256. *)

val hello : user:string -> nonce:string -> string
val respond : password:string -> hello:string -> string -> string * string
(** The answer to the server's challenge, and what the server has to say to that. *)
