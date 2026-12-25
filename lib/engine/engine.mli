(** A database in a directory.

    {[
      let db = Engine.open_ ~sw "/var/lib/app/main" in
      let people = Engine.collection db "people" in
      let _id = Engine.insert db people (Bson.doc [ ("name", Bson.str "ada") ]) in
      Engine.find db people ~sort:(Bson.doc [ ("name", Bson.int 1) ]) (Bson.doc [])
    ]}

    Reading takes no lock and sees the state of one moment, from any domain. Writes are done one after the other, and those that
    come at the same time are one transaction of the file, and wait for the disk together. What a write that has returned is safe
    from is said by the [durability] that the database was opened with, see {!Url.durability}; {!sync} waits for the disk whatever
    that is. Others can read a write a moment before it is on the disk.

    What MongoDB refuses raises {!Query.Refused.Refused}, a full disk {!Store.Full_disk}, and a damaged file {!Store.Damaged}; nothing
    of such a write remains. After {!Store.Disk_failed} the database can only be read.

    Several processes can have one database open, and whoever observes hears of what each of them writes, but only once that is on
    the disk. *)

type t
type collection = Catalog.collection

val open_ :
  sw:Eio.Switch.t ->
  ?name:string ->
  ?durability:Store.durability ->
  ?map_size:int ->
  ?max_dbs:int ->
  ?query_limit:int ->
  ?above:Bell.t ->
  ?log:Oplog.reach ->
  string ->
  t
(** Makes the directory if it is not there. A process can open it only once, for which there is {!Databases}. Who writes in another process is not waited
    for, unless that one has it open with [No_sync] and here it is to be safe.
    @param name what [$out] and [$merge] call this database, if they do; that of the directory unless given
    @param durability [Full] unless given
    @param map_size the most bytes the file can grow to, 64 terabytes
    @param max_dbs how many collections and indexes there can be, 4096; beyond it is refused (264)
    @param query_limit the documents that one query may give or sort; beyond it is refused (292)
    @param above is rung whenever something was written here, by whatever process, if anybody waits in this database
    @param log one that is new keeps a log from the beginning, see {!keep_log}
    @raise Other_format for a file that another version of Burrow wrote and this one cannot read, or that is none of Burrow

    Raises [Sys_error] if the directory cannot be made or its files cannot be opened. *)

exception Other_format of string
(** It says which directory that is, and what to do. *)

val close : t -> unit
(** After what is waiting has been written and, unless it is [No_sync], is on the disk, and once nobody reads any more: a function
    that is called while documents are read must not call this. The end of [sw] does it as well. Using it afterwards raises
    {!Closed}.

    It waits for the function of {!together}, which ends by itself, and gives up what was begun with {!begin_txn} in this thread and is
    still open. So a program that fails in the middle of a transaction can close the database on its way out, and tell why it has
    failed. *)

exception Closed

val is_closed : t -> bool

val destroy : t -> bool
(** Closes a database without collections, and deletes its files. [false], and they stay, if there is a collection, or another
    process has the database open. *)

(** {2 Transactions} *)

type session
(** What is written in it is seen by it alone until it is committed. All other writes wait meanwhile.

    It is for one at a time. Who writes in it, or commits it, while another fiber is in the middle of something in it, gets an [Invalid_argument], as does who
    reads in the middle of a write. Many can read in it at once, and in a snapshot always. *)

val begin_txn : ?snapshot:bool -> ?awaited:bool -> t -> session
(** Whoever begins one has to end it, also when something fails, for nobody else can write before that. If the database is closed
    first, nothing of it is written and using it raises {!Closed}, unless it is [awaited]: then closing waits for its end.

    A [snapshot] is the state of this moment, to be read from for a while. It stops no one from writing, and a write in it is
    refused. What it sees is kept meanwhile, in the file, also if it was changed or removed since, or its collection dropped. *)

val commit_txn : t -> ?by:Bson.t -> session -> unit
(** Whether it succeeds or fails, the session is over then, and using it raises [Invalid_argument].
    @param by whose transaction it is, as change streams tell it: [{txnNumber, lsid}] *)

val abort_txn : t -> session -> unit
(** Nothing happens to one that is over already. *)

val moment : session -> int
(** The number of the last commit before it, which grows by one with each: if that of another one is the same, both began from
    the same state. *)

val transaction_held_for : t -> float option
(** The seconds since the open one began. *)

val others_wait : t -> bool
(** Whether somebody waits to write. *)

val together : t -> ?alone:bool -> ?heeds:bool -> (session -> 'a) -> 'a
(** All that a function writes as one, along with what others write at this moment, which costs less than a transaction. The
    function must not wait for anything, and may be called twice. If it raises, nothing of it is written.
    @param alone is needed if it may write into a collection that does not exist yet
    @param heeds stops ({!Held}) where a {!draft} has changed the same, which is refused at its end otherwise *)

val part : session -> (session -> 'a) -> 'a
(** What the function writes is there with the rest of the transaction or, if it raises, nothing of it is.

    Without that, nothing of a transaction can be kept once something has failed in its middle, as a change of many documents that is refused after some of
    them: whatever is done with it afterwards raises the same again, and so does its end. *)

val aside : session -> (unit -> 'a) -> 'a
(** For what a write asks when it reads its condition, as the functions in [system.js]: in the middle of a write nobody else may ask anything. *)

val is_heeding : session -> bool
(** Whether {!Held} can be raised in it: a draft has changed something. Those who want to keep what they have written before that do the rest as
    a {!part}. *)

val clash : session -> (Query.Key.spec * Bson.t list) option
(** What the last refusal of a duplicate (11000) in it was about: the index, and the key that is taken. *)

val invalid : session -> Bson.t option
(** The last document in it that the validation of its collection did not take (121). *)

val on_misfit : session -> (Bson.t -> unit) -> (session -> 'a) -> 'a
(** Hears of each document that is written although it does not fit, for that is what {!Validation.Warn} asks for. Others wait meanwhile. *)

val unchecked : session -> (session -> 'a) -> 'a
(** What the function writes is not validated. *)

val verbatim : session -> (session -> 'a) -> 'a
(** An empty timestamp in a new document stays one. Otherwise it stands for the time of this moment, as in MongoDB. *)

(** {3 Several databases}

    Each has files of its own, and yet they can change in the same moment.

    {[
      let order shop stock n =
        let orders = Engine.collection shop "orders" and items = Engine.collection stock "items" in
        Engine.in_all [ shop; stock ] (fun session ->
            ignore (Engine.insert shop ~tx:(session shop) orders (Bson.doc [ ("item", Bson.int n) ]));
            let one_less = Bson.doc [ ("$inc", Bson.doc [ ("left", Bson.int (-1)) ]) ] in
            ignore (Engine.update stock ~tx:(session stock) items ~multi:false ~upsert:false (Bson.doc [ ("_id", Bson.int n) ]) one_less))
    ]} *)

val in_all : t list -> ?by:Bson.t -> ((t -> session) -> 'a) -> 'a
(** What the function writes is there in all of these databases from one moment on or, if it raises, in none, and neither the end of this process nor a
    power failure can part them. Meanwhile nobody else writes there. With [Full] all of it is on the disk when this returns, and what was read as well.
    After a power failure each may ask another one about the last tenth of a second. So all of them have to be where they were when one is opened again.
    @param by as in {!commit_txn}. Then it has one time in all of their logs, and otherwise they come one after the other there, as they are given. *)

val in_order : t list -> t list
(** Each once. Whoever holds the transactions of several databases at a time ({!begin_txn}) begins them in this order, as {!in_all} does it: then no two
    wait for one another. *)

(** {3 Many at a time}

    Whoever takes their time between one write and the next must not make all others wait. A draft is for that: a database of one's own, which
    begins as this one is now, and whose changes come into this one at the end.

    {[
      let move db amount ~from ~into =
        let draft = Engine.draft db in
        let accounts = Engine.collection draft "accounts" in
        let add n id =
          Engine.update draft accounts ~multi:false ~upsert:false (Bson.doc [ ("_id", id) ]) (Bson.doc [ ("$inc", Bson.doc [ ("amount", Bson.int n) ]) ])
        in
        match add (-amount) from, add amount into with
        | _ -> Engine.commit_draft draft ()
        | exception e -> Engine.end_draft draft; raise e
    ]} *)

type state
(** What is in a database at some moment. *)

val draft : ?at:state -> t -> t
(** All that reads and writes documents can be used with it, and with collections that it was asked for, and what makes collections, and indexes of those
    that it has made. Whatever else is done to a collection is refused (263), as in a transaction of MongoDB. It is one itself, and {!begin_txn}, {!in_all}
    and this raise [Invalid_argument] for it, while the function of {!together} is a part of it. It waits for nobody, nobody waits for it, and any number of
    them can be open. What it writes stays in memory, up to a gigabyte. Like a {!session} it is for one at a time.

    Of two that change the same document the second is refused (112) when it does so, and so is one that comes after somebody has changed the
    document in the database itself. The same holds for a key of a unique index. What a draft only reads may change meanwhile. After a write was
    refused, for whatever reason, there is only {!end_draft}: {!commit_draft} raises the same again.
    @param at what it begins with, instead of what is there now; it lets go of that at its end *)

val commit_draft : t -> ?by:Bson.t -> ?pace:(unit -> unit) -> ?note:(t -> session -> unit) -> unit -> unit
(** From now on everybody sees what it has changed, beside all that others have done meanwhile. It takes as long as there are changes. Whether it
    succeeds or fails, the draft is over.
    @param by as in {!commit_txn}
    @param pace is called when its turn to write has come, and now and then after that. If it raises, nothing is written
    @param note may write more in the same transaction, into the database that it is given. It is not called if nothing has changed, and again if what it has
    written the first time was given up.
    @raise Query.Refused.Refused (112) if somebody has changed the same who did not heed it *)

val commit_drafts : t list -> ?by:Bson.t -> ?pace:(unit -> unit) -> ?note:(t -> session -> unit) -> unit -> unit
(** The same for drafts of several databases: all of it is there from one moment on, or nothing, as with {!in_all}. Those who come while others are at it
    go together, and share the trips to the disk. *)

val end_draft : t -> unit
(** Nothing of it has ever been there. Of one that is over, it is nothing. *)

val drafted : t -> int
(** The bytes of memory that a draft has for what it has written. *)

val has_written : t -> bool
(** Whether a draft has changed anything. *)

val now : t list -> Clock.time * (t * state) list
(** What is there in each of these databases, all at the same moment: nothing that was written into one of them later than something that the state of
    another one does not have, and no half of a commit. One that was seen in some other database before is there, too. Drafts can begin there at any time. A
    database that is just being closed is left out.

    All that was written until the time is there. *)

val forget : state -> unit
(** For each that no draft has begun with. The files grow as long as it is kept. *)

val states : t -> int
(** How many states of the database the drafts of it have begun in that are open. Each has a place among those who read, and there are 1024. *)

val is_own : collection -> bool
(** Whether the draft that it is of has made it, so that nobody else knows it yet. *)

type holder
(** Who has a draft open. *)

exception Held of holder
(** Is raised in {!together} for who heeds them. *)

val await_end : holder -> unit
(** Until that draft is over. *)

val holders : t -> string list -> holder list
(** Those that have asked for one of these collections, and found it there. *)

(** {2 Collections} *)

val collection : t -> string -> collection
(** Always the same for a name. It is made with its first document, index or validation. *)

val collection_opt : t -> ?tx:session -> string -> collection option
(** If there is one, which in a transaction can be its own. Of a snapshot it is as it was then, and says so ({!kind}, {!indexes}): to be read, and not to be
    changed. *)

val collection_names : ?tx:session -> t -> string list
val name : collection -> string

val create_collection :
  t -> ?tx:session -> ?uuid:string -> collection -> ?collation:Query.Collation.t -> ?storage:Bson.t -> ?validation:Validation.t -> ?images:bool ->
  ?kind:Kind.t -> unit -> unit
(** Without a document: for who wants to see it listed, or another {!Kind} of collection than an ordinary one. Nothing happens if it is
    there already.
    @param uuid 16 bytes that another server has for it: a new one is made if they are not said
    @param collation see {!ensure_collation}
    @param storage what was said of the storage engine, which means nothing here and is given back by {!val:storage}
    @param images its documents are in the log as they were before each change, too, for change streams that ask for that
    @raise Query.Refused.Refused (48) if that is of another kind, or has another collation *)

val ensure_collation : t -> ?tx:session -> collection -> Bson.t -> unit
(** The one that all has in this collection which says none, and the [_id]s too. Another one belongs to it from its beginning: it is made
    here if it is not there yet.
    @raise Query.Refused.Refused (48) if it is there with another one, or without *)

val vars : t -> ?tx:session -> collection -> Query.Vars.t -> Query.Vars.t
(** What an operation in this collection is read with that says this: with the collation that all has there, if it names none.
    @raise Query.Refused.Refused (167) for a view with another one *)

val collation : collection -> Query.Collation.t option
(** See {!ensure_collation}. *)

val kind : collection -> Kind.t
val is_view : collection -> bool

val has_images : collection -> bool
val storage : collection -> Bson.t option
(** See {!create_collection}. *)

val options : collection -> Bson.t
(** As [listCollections] shows them. *)

val is_made_with : collection -> ?collation:Query.Collation.t -> ?storage:Bson.t -> images:bool -> Validation.t option -> Kind.t -> bool
(** Whether [create] with these options would make one like that. *)

val check_view : t -> ?shown:(string -> string) -> ?collation:Query.Collation.t -> string -> Kind.view -> unit
(** Whether the view with this name can be this one, which {!create_collection} and {!modify} look at as well.
    @param shown how to name collections if it cannot
    @raise Query.Refused.Refused *)

val modify : t -> ?tx:session -> collection -> Bson.t -> unit
(** With options as [collMod] has them: see {!Kind.changed} and {!Validation.changed}, [changeStreamPreAndPostImages], and
    [{index: {name, expireAfterSeconds, hidden, prepareUnique, unique, forceNonUnique}}]. The index stays as it is, however large: only
    from when on a document expires is another time, or it is not used for queries any more, or refuses other documents.
    {[ Engine.modify db sessions Bson.(doc [ ("index", doc [ ("name", str "at_1"); ("expireAfterSeconds", int 600) ]) ]) ]}
    @raise Query.Refused.Refused (359) for one that cannot be unique, because some documents are {!alike} *)

val cap : t -> ?tx:session -> collection -> size:int -> unit
(** Makes it a capped one, in which the newest documents stay that have no more than so many bytes. Its other indexes go, and it has
    another UUID. *)

val uuid : collection -> string
(** 16 bytes. Another one if it is dropped and comes back. *)

val drop_collection : t -> ?tx:session -> string -> unit
(** With its indexes and validation. The {!type-collection} can still be used, and is then new. A transaction that has dropped it, or
    put another one in its place, cannot use it any more (263). *)

val drop_all : t -> unit
(** Every collection. Change streams hear of the end of the database. *)

val rename_collection : t -> ?tx:session -> ?replace:bool -> string -> into:string -> unit
(** With its indexes and validation, and nothing is copied. An observer sees the documents go from one and come to the other.
    @param replace drops the collection that has the name. Without, that is refused (48) *)

(** {2 Documents} *)

type updated = Write.updated = { matched : int; modified : int; upserted : Bson.t option }

(** Some arguments are common to many of these:
    - [tx], the transaction to work in;
    - [vars], what [$$name] stands for in a selector, a projection and a pipeline, and the collation if it is not that of the collection;
    - [make_id], for a document that comes without an [_id];
    - [pace], called again and again while documents are looked at, and for each that is written. It may let other fibers run,
      or raise to end it all;
    - [effort], which is told what was read for it;
    - [hint], the name of the one index that it is to use, whether another would be better or not. *)

val insert : t -> ?tx:session -> ?effort:Effort.t -> ?make_id:(unit -> Bson.t) -> collection -> Bson.t -> Bson.t
(** Gives back the [_id], an ObjectId made here if there was none. *)

val insert_encoded : t -> ?tx:session -> ?effort:Effort.t -> ?make_id:(unit -> Bson.t) -> collection -> string -> unit
(** The same for one that is encoded already, which is faster: mostly it can be kept as it is, and nobody has to read it.
    @raise Codec.Malformed if it is none *)

val insert_raw : t -> ?tx:session -> ?effort:Effort.t -> collection -> Bson.t -> unit
(** All measurements of a bucket as a [mongod] has it, [{_id, control, meta, data}], into a time series. {!raw_buckets} gives such ones.
    @raise Query.Refused.Refused (121) if it is none, and (11000) if it is there already *)

val insert_many : t -> ?tx:session -> ?ordered:bool -> collection -> Bson.t list -> (Bson.t, exn) result list
(** In one go. If one is refused the others go in all the same, unless they come after it and are [ordered] (yes, if not
    said): then the list ends there. *)

val update :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> collection -> multi:bool -> upsert:bool -> ?sort:Bson.t ->
  ?filters:Bson.t list -> ?vars:Query.Vars.t -> ?make_id:(unit -> Bson.t) -> Bson.t -> Bson.t -> updated
(** All documents that match or none.
    @param sort says which is the first, if only one is to be updated
    @param filters the [arrayFilters] *)

val remove :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?multi:bool -> ?vars:Query.Vars.t -> collection ->
  Bson.t -> int

val find_and_modify :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?sort:Bson.t -> ?fields:Bson.t -> ?upsert:bool -> ?filters:Bson.t list ->
  ?vars:Query.Vars.t -> ?make_id:(unit -> Bson.t) -> collection -> Bson.t -> [ `Remove | `Update of Bson.t ] -> Bson.t option * Bson.t option * updated
(** Changes the first document that matches, and gives it back as it was and as it is, for {!Observer.project} to show.
    @param fields what of it will be shown, which may be how well it answers a [$text] *)

val find :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?vars:Query.Vars.t -> ?sort:Bson.t -> ?skip:int -> ?limit:int ->
  ?fields:Bson.t -> collection -> Bson.t -> Bson.t list

val find_one : t -> ?tx:session -> ?vars:Query.Vars.t -> ?sort:Bson.t -> ?skip:int -> ?fields:Bson.t -> collection -> Bson.t -> Bson.t option

val get : t -> ?tx:session -> collection -> Bson.t -> string option
(** The document with this [_id], encoded: the shortest way to one. *)

val count :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?most:int -> ?vars:Query.Vars.t -> collection -> Bson.t -> int
(** @param most counts no further than that *)

val distinct :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?vars:Query.Vars.t -> collection -> string -> Bson.t -> Bson.t list

val aggregate :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?vars:Query.Vars.t -> ?sort:Bson.t -> collection ->
  Bson.t list ->
  Bson.t list
(** Reads all collections in the state of one moment. [$out] and [$merge] write all or nothing, and hold only as much as the stages before
    them have to, unless the pipeline reads what it writes.
    @param sort [{$natural: -1}], for documents that the pipeline does not begin to sort *)

val aggregate_encoded :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?hint:string -> ?vars:Query.Vars.t -> ?sort:Bson.t -> collection ->
  Bson.t list ->
  string list
(** The same for who only hands them on, as {!Burrow_core.Codec.encode} makes them: groups were never anything else then.
    @raise Query.Refused.Refused (10334) if one is larger than a client takes, see {!Burrow_core.Limits.encode_made} *)

val below : t -> ?tx:session -> collection -> collection * Bson.t list
(** What a view shows: the collection at the bottom, and the stages over it. All that reads does this by itself. A collection that is
    no view is its own bottom.
    @raise Query.Refused.Refused (165) if there are too many above each other *)

val aggregate_over :
  t -> ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?vars:Query.Vars.t -> ?behind:bool -> Bson.t Seq.t -> Bson.t list -> Bson.t list
(** The same over documents that are in no collection, as those of [$documents].
    @param behind such a stage comes before these, so that none of them is the first *)

val plan :
  t -> ?tx:session -> ?hint:string -> ?min:Bson.t -> ?max:Bson.t -> ?vars:Query.Vars.t -> ?sort:Bson.t -> ?skip:int -> ?limit:int ->
  ?single:Query.Grouping.single -> ?wanted:Query.Calculation.wanted -> ?facets:Query.Aggregate.facets -> collection -> Bson.t ->
  Query.Plan.about Query.Plan.t option
(** How a query would be answered: which indexes it reads, from where to where. [None] if the collection is not there.
    @param single one document of each group is enough
    @param wanted what is done with the documents, if that can be done without them
    @param facets the parts that they are for: then it is what several of them share, or else how the first one is answered
    @raise Query.Refused.Refused (166) for a view: ask with its pipeline, see {!below} *)

val explain : t -> ?vars:Query.Vars.t -> ?sort:Bson.t -> ?limit:int -> collection -> Bson.t -> Bson.t
(** Which index a query uses: [stage] is [COLLSCAN], [IXSCAN], [IDHACK] or [OR]. *)

(** {3 In parts}

    For a result that should not be in memory all at once. In between nothing is held, others write, and what comes next is
    as it is then: without what is gone meanwhile. If the whole collection is, that is refused (175). Through an index only the place in it is
    kept, so that a document that is moved there meanwhile can come twice, or not at all, as with MongoDB. *)

type cursor

val cursor :
  t -> ?tx:session -> ?hint:string -> ?min:Bson.t -> ?max:Bson.t -> ?vars:Query.Vars.t -> ?sort:Bson.t -> ?skip:int -> ?limit:int -> ?fields:Bson.t ->
  ?only:string list -> ?tail:bool -> ?through:Query.Aggregate.t -> collection -> Bson.t -> cursor
(** @param tx in which it will be read, as {!next} is told as well
    @param min only what lies in the index of the [hint] from this key on: [{a: 1, b: 5}], with a value for each of its fields
    @param max up to and without this one
    @param only for a pipeline that goes on with them, and asks for no more than what is at these paths: {!Query.Aggregate.paths}
    @param tail for a capped collection in its natural order: it does not end, and what is written later comes too; see {!await}
    @param through the documents come from {!next} with what these stages, which go on with them, ask for beside the fields: see {!Query.Scored} *)

val raw_buckets : t -> ?sort:Bson.t -> collection -> cursor
(** Of a time series not the measurements, but its buckets as a [mongod] has them, for {!insert_raw}. {!next} can give a few more of them
    than it is asked for.
    @param sort [{$natural: -1}] *)

val next : ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> ?bytes:int -> cursor -> int -> Bson.t list
(** @param bytes no more than what takes so many where it lies, but one at least *)

val next_encoded : ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> cursor -> docs:int -> bytes:int -> string list
(** Without a projection they are as they lie on the disk. *)

val next_gathered : ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> cursor -> docs:int -> bytes:int -> Codec.apart
(** The same for who sends them on: as one array, in memory that is not OCaml's. It is to be given back, see {!Gathered.give_back}. *)

val pass : ?tx:session -> ?pace:(unit -> unit) -> ?effort:Effort.t -> cursor -> int
(** To its end, and how many documents it would have given on the way. *)

val at_end : cursor -> bool
(** That there may be more does not mean that there is. *)

val held : cursor -> int
(** The bytes that it takes to know what is still to come, more or less. That is nothing if an index has it in its order, and else the keys of all documents that
    are left. *)

val await : t -> ?of_:collection -> seconds:float -> (unit -> 'a option) -> 'a option
(** Looks, and again after each write to the collection, or to any, until there is something or so much time has passed. In
    between it does nothing at all, however many wait and whichever process writes.
    {[
      let log = Engine.cursor db ~sort:(Bson.doc [ ("$natural", Bson.int 1) ]) ~tail:true c (Bson.doc []) in
      Engine.await db ~of_:c ~seconds:1. (fun () -> match Engine.next log 100 with [] -> None | some -> Some some)
    ]} *)

val listening : t -> (unit -> 'a) -> 'a
(** While the function runs, what other processes write is noticed here at once, and rings the bells as well. For who waits for one that
    is above several databases. *)

val on_scan : (string -> selector:Bson.t -> unit) ref
(** Told of each query that reads a whole collection to find some of it, for want of an index. For tests; a query with an
    index never looks here. *)

(** {2 Observing}

    What several commits have changed can be told as one change, if it is too much to keep it all in memory or if another process has
    written it: what counts is what became of a document. In between the file cannot use the pages again that hold the state
    which observers have heard of. *)

val observe : t -> collection -> ?settled:(unit -> unit) -> Backend.query -> (Observer.move -> unit) -> unit -> unit
(** The documents of the query as [Added], then what happens to them, until the result is called. {!Observer.by_fields} and
    {!Observer.by_document} make the function out of three. It may write. If it takes so long that a thousand commits wait for it, it hears of the next ones
    in one piece. What cannot be read any more, in a file that is damaged, is gone for it.
    @param settled is called after all that was there, and after all that a commit has changed *)

val observe_count : t -> collection -> ?collation:Bson.t -> Bson.t -> (int -> unit) -> unit -> unit
(** How many match, counted once, and again each time when it is another number. *)

val watch : t -> collection -> (Backend.change -> unit) -> unit -> unit
(** Tells of each change from now on, until the result is called. *)

val fence : collection -> (unit -> unit) -> unit
(** Calls back when the observers have heard of everything that this process has written so far. *)

(** {2 Indexes and validation} *)

val ensure_index :
  ?partial:Bson.t -> ?expire_after:float -> ?options:(string * Bson.t) list -> ?collation:Bson.t -> t -> ?tx:session -> ?pace:(unit -> unit) ->
  collection -> name:string -> keys:Bson.t -> unique:bool -> sparse:bool -> unit
(** Does nothing if there is this index already, and waits for it if somebody is building it. Others write while it is built, except for a [unique] one.
    If the process ends meanwhile, it is built when the database is opened again. One that is made in a transaction is built in it.
    @param partial only documents that match are in it
    @param expire_after documents are removed so many seconds after the date in the field
    @param options see {!Query.Key.val-spec}
    @param collation the one of the collection if there is none *)

val create_indexes : t -> ?tx:session -> ?pace:(unit -> unit) -> collection -> Query.Key.spec list -> unit
(** The same for several: all of them, or none if one is refused, or dropped by somebody else meanwhile (276). Each has the collation that its
    specification says, or none. *)

val drop_indexes : t -> ?tx:session -> ?names:string list -> collection -> unit
(** All of them, or those with these names. One can be dropped while it is built, but then those that are built with it go as well.
    @raise Query.Refused.Refused (27) if these are not all named, or others with them *)

val drop_index : t -> ?tx:session -> collection -> name:string -> unit

val indexes : ?tx:session -> ?unfinished:bool -> collection -> Query.Key.spec list
(** Those that can be used, which in a transaction are its own as well.
    @param unfinished also those that are being built *)

val index_names : ?unfinished:bool -> collection -> string list

val on_id : collection -> Query.Key.spec option
(** What finds the [_id]s, for the documents lie by them. It is not among the {!indexes}; views and time series have none. *)

val number_of_indexes : ?tx:session -> ?unfinished:bool -> collection -> int
(** With the one on the [_id], unless that is the documents themselves, as in a clustered collection. There can be {!Query.Key.most}. *)

val alike : t -> ?tx:session -> ?pace:(unit -> unit) -> collection -> string -> bytes:int -> Bson.t list list * bool
(** The [_id]s of documents that have a key of the index with this name together, key by key, until they take so many bytes; and whether
    these are all. *)

val validation : collection -> Validation.t option

val set_validation : t -> ?tx:session -> collection -> Validation.t option -> unit
(** What is there already stays. *)

val expire : t -> unit
(** Removes what has expired, as happens every minute by itself. A copy, see {!oplog_follow}, leaves that to the other database. *)

val is_at_work : t -> bool
(** Whether something in it happens by itself as long as it is open: documents expire, or an index is built that was not finished. *)

type expired = { passes : int; documents : int }

val expired : t -> expired
(** How often that was done, and how many documents went, since the database was opened. *)

(** {2 Notes}

    What a program keeps beside its documents: in no collection, in no log, and no live query hears of it. In a transaction
    it is written with the rest or not at all. *)

val note : t -> ?tx:session -> string -> string option -> unit
(** Under a key of up to 500 bytes; [None] removes it. With a draft it is for the [note] of {!commit_draft}. *)

val noted : t -> ?tx:session -> string -> string option
val notes : t -> (string -> string -> 'a option) -> 'a list
(** What a function makes of each key and what stands under it. *)

(** {2 Operation} *)

val backup : t -> ?compact:bool -> string -> unit
(** The state of this moment, into a new directory that can be opened as a database. Others go on writing. Raises [Sys_error] if there is one already.
    @param compact without the room that is free in it, which takes more of the processor: so it is if nothing is said *)

val usage : t -> Store.usage

type sizes = {
  documents : int;
  weight : int;  (** the bytes of the documents by themselves *)
  exact : bool;  (** a large collection is weighed by the first hundred thousand of them *)
  bytes : int;  (** what they take in the file *)
  index_bytes : (string * int) list;
}

val sizes : t -> ?tx:session -> ?pace:(unit -> unit) -> collection -> sizes

val check : t -> ?pace:(unit -> unit) -> collection -> Check.t
(** Reads all of it, as it is at this moment, while others go on. *)

val rebuild_indexes : t -> ?pace:(unit -> unit) -> collection -> (Query.Key.spec -> bool) -> unit
(** Makes those that this is true of anew from the documents, at once, while all who want to write wait. It is only for one that
    {!check} found wrong, or to have its entries in order again; the log says nothing of it.
    @raise Query.Refused.Refused (11000) if a unique one cannot be, and then nothing is changed *)

val sync : t -> unit
(** Waits until all that was written is on the disk, by whomever: at any level, this is what [Full] does for each write. All who
    wait at a time wait for the same.

    {[
      let id = Engine.insert db orders order in
      Engine.sync db;
      confirm id
    ]}

    @raise Store.Disk_failed *)

val durability : t -> Store.durability

(** {2 The log}

    What change streams, replicas and a backup that is to be taken forward need. Without it a write costs about half as much. *)

val log : t -> Oplog.reach option

val keep_log : t -> Oplog.reach option -> unit
(** Whether there is one, and how far back it goes. A new database has none. It is remembered in the database, for all processes that
    write to it.
    {[
      Engine.keep_log db (Some { Oplog.usual with seconds = 3600. })
    ]} *)

val oplog_last : ?tx:session -> t -> Oplog.place
(** The newest entry, or the last one in that transaction. *)

val oplog_saved : ?least:Oplog.place -> t -> Oplog.place
(** The newest of those that are on the disk, as far as somebody has waited for it, or of all if this is [No_sync]. It is for whoever
    takes entries to another machine: after a power failure that one must not have what is not here any more.
    @param least is waited for, and up to 20 milliseconds more if somebody has done so just now *)

val oplog_known : t -> upto:Oplog.place -> now:Clock.time -> Clock.time
(** For who has read the log up to that place: that was all with this time or an earlier one, and nothing like that can come any more. It is
    [now], or the time of the place if there is something behind it or something is just being written, or if this is a copy, see
    {!oplog_follow}. *)

val settle : t -> Clock.time -> unit
(** From then on all that has this time or an earlier one can be read, and nothing like that can come any more. It waits for who is just
    ending a transaction, and for no other. The time is no later than the present, or than what another database has. *)

val present : t -> Clock.time
(** All that was written up to this time is seen by who reads from now on. *)

val written : Clock.time ref Eio.Fiber.key
(** For who wants to know when something was written: in a fiber that has this bound it is set by every commit to its time, if the log is
    kept.
    {[
      let last = ref Clock.none in
      Eio.Fiber.with_binding Engine.written last (fun () -> Engine.insert db orders order)
    ]} *)

val time : t -> session -> Clock.time
(** Of a snapshot that was just begun: all that was written up to then is in it, and nothing later. It is the time of the last write
    in it if somebody is writing, and otherwise the present. *)

val oplog_first : t -> int
(** The number of the oldest entry, or of the next one if there are none. *)

val oplog_sizes : t -> sizes
(** Of the log, whose entries are its documents. *)

val oplog_at : t -> Clock.time -> Oplog.place option
(** Behind all that is not later than this time, with what is just being written; [None] if the log does not go back so far. *)

val oplog_transaction : t -> Clock.time -> int option
(** The number of the first entry that has exactly this time. *)

val oplog_read : t -> after:int -> ?upto:Oplog.place -> ?of_:collection -> ?bytes:int -> int -> (Oplog.entry list * Oplog.place) option
(** Looks at so many of the entries behind this one, or until those that it gives have so many bytes, and says how far it got; [None]
    if some of what came after it is not kept any more.
    @param upto a place that {!oplog_last} has given: no further than that. Who reads on and on needs it, for others write meanwhile
    @param of_ gives only those of this collection, and all that are of the catalog *)

val oplog_follow : t -> unit
(** From now on this is a copy, and what comes was written elsewhere a while ago: that nothing was written until some time is not said of
    it, for that cannot be known. This is remembered in the database, and ends with the first write that is its own. *)

val oplog_apply : t -> Oplog.entry list -> unit
(** What was written elsewhere, into a copy, see {!oplog_follow}. The entries become part of the log here with their numbers, in the same
    transaction, so {!oplog_last} says how far it has got, whenever it was interrupted. *)
