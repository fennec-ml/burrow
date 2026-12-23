(** Asks a MongoDB endpoint, Burrow's or another, with commands. For tools and replicas; a program that works with a server's
    data has [burrow-mongoc].

    {[
      let c = Client.connect ~sw ~net ~login:("ops", password) address in
      Client.run c ~db:"shop" [ ("count", Bson.str "orders") ]
    ]} *)

type t

val connect : sw:Eio.Switch.t -> net:_ Eio.Net.t -> ?tls:Tls.Config.client -> ?login:string * string -> Eio.Net.Sockaddr.stream -> t
(** @param login user and password, for SCRAM-SHA-256
    @raise Burrow_core.Query.Refused.Refused (18) if they are wrong
    @raise Impostor if the server does not prove that it knows the password as well *)

exception Impostor

val run : t -> db:string -> (string * Bson.t) list -> Bson.t
(** The answer to a command. From several fibers they go one after another.
    @raise Burrow_core.Query.Refused.Refused if it is an error *)

val ask : t -> db:string -> (string * Bson.t) list -> Bson.t
(** The answer, even if it is an error: with its [code], and the [errorLabels] that say what to do about it. *)
