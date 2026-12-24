(** A transaction whose changes nobody sees before it is committed, and which holds up nobody until then.

    It goes on from the state in which it began, and has a catalog and a log of its own ({!Store.draft}). What it leads to is brought to where
    all documents are when it is committed: the documents that are not the same any more, whatever became of them in between, and what the log
    is told. So a commit takes as long as there are changes, and not as long as the transaction took.

    Nothing may have become of these documents meanwhile. That is found out as early as it can be: each is claimed when it is written for the
    first time, and compared with the newest state. Who is second is refused (112). What a transaction has only read may change.

    {[
      let draft = Draft.begin_ ~name:"shop" t (Claims.none ()) (Snapshot.take store) in
      ignore (Draft.write draft (fun w -> Write.insert (Draft.own draft) w orders doc));
      (* w is of the writer of all here *)
      Draft.bring draft w;
      Draft.end_ draft
    ]} *)

type t

val begin_ : name:string -> Write.t -> Claims.t -> Snapshot.t -> t
(** From this state, which it lets go of when it is over.
    @param name of the database, for what is told *)

val own : t -> Write.t
(** Its catalog and its log, for its statements. *)

val began : t -> int
(** The number of the state that it goes on from. *)

val read : t -> (Catalog.t -> [ `R | `W ] Store.txn -> 'a) -> 'a

val write : t -> (Write.work -> 'a) -> 'a
(** If something is refused in it, all that is left to do is to {!end_} it.
    @raise Query.Refused.Refused (112) if another one was faster *)

val check_whole : t -> unit
(** To be called before {!bring}. It raises what a {!write} has raised, and so does all that is read or written after that. *)

val using : t -> (unit -> 'a) -> 'a
(** For what looks into its catalog otherwise. The database is not closed meanwhile. *)

val has_written : t -> bool

val bytes : t -> int
(** Of memory, that it has for what it has written. *)

val names : t -> string list
(** The collections that it has asked for, and that are not its own. At any time, and none once it is over. *)

val owner : t -> Claims.owner

val bring : t -> Write.work -> unit
(** All that it has changed, into this transaction, which goes on from the newest state.
    @raise Query.Refused.Refused (112) if somebody has changed the same, and then this transaction has to be given up *)

val let_go : t -> unit
(** Of what it has claimed. After it was brought, that is as soon as all others can see it. *)

val end_ : t -> unit
(** To be called once at least, whatever became of it. *)
