(** SCRAM-SHA-256 (RFC 5802 and 7677), how MongoDB's clients log in: neither side sends the password or could learn it from
    what is sent, and both prove that they know it.

    Nothing here is random or waits. The caller brings the nonces and the salt, and carries the messages. *)

exception Failed
(** Without a reason, for the other side is not to learn one. *)

type credential
(** What a server keeps of a password. It does not give the password away. *)

val salt_length : int
(** 28 bytes. Drivers refuse any other. *)

val credential : ?iterations:int -> salt:string -> string -> credential
(** Of a password, which takes some ten milliseconds on purpose. One that is not ASCII has to be in the form that SASLprep
    gives it (NFKC), as drivers send it. *)

val nobody : secret:string -> string -> credential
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

(** {2 The client} *)

val hello : user:string -> nonce:string -> string
val respond : password:string -> hello:string -> string -> string * string
(** The answer to the server's challenge, and what the server has to say to that. *)
