(** Errors on demand: how does a program bear it when a command fails, or its connection is lost?

    {v db.adminCommand({ configureFailPoint: "failCommand", mode: { times: 1 },
                    data: { failCommands: ["insert"], errorCode: 91 } }) v}

    These are fail points that MongoDB has under [enableTestCommands], and that the suites of its drivers are made with:

    - [failCommand]: the [failCommands] wait ([blockConnection], [blockTimeMS]), lose their connection ([closeConnection]), are
      refused ([errorCode], [errorLabels]), or have a [writeConcernError]; all of them or those of an [appName] or a [namespace]
    - [onPrimaryTransactionalWrite]: a numbered write or a commit is done, but its answer is lost; with a
      [failBeforeCommitExceptionCode] it is not done either
    - [failGetMoreAfterCursorCheckout]: a [getMore] is refused with [errorCode], and its cursor is gone
    - [maxTimeAlwaysTimeOut]: whatever has [maxTimeMS] is out of time

    An endpoint has them only if it is opened with [test_commands]. *)

(**/**)

(* what the server does with them *)

type t

exception Closed
(** Instead of an answer the connection ends. *)

val make : topology:Bson.t -> t
(** @param topology goes with errors that say that a server is no primary any more, so that a driver sees that they are not true *)

val configure : t -> Bson.t -> Answer.t
(** [configureFailPoint]. *)

val more : t -> limited:bool -> unit
(** For a [getMore] that has its cursor.
    @param limited whether that may take only so long
    @raise Burrow_core.Query.Refused.Refused if it is to fail *)

val command : t -> Peer.t -> Running.t -> names:string list -> db:string -> beside:int -> Bson.t -> (unit -> Answer.t) -> Answer.t
(** The answer that the function gives to this command, unless it is to fail.
    @param names all that it is called
    @param beside how many documents came beside it
    @raise Closed *)
