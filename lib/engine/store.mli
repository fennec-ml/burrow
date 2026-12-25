(** What a database is on the disk: what its writes wait for, what can go wrong there, and how much room it takes. A program meets these through
    {!Engine}:

    {[
      match Engine.insert db orders order with
      | _id -> `Taken
      | exception Store.Full_disk -> `Not_now
    ]} *)

(**/**)

(* Keys and values on disk, in LMDB: any number of readers, each with the state as it was when it began, and one writer. *)

type t

type +'m txn constraint 'm = [< `R | `W ]

type db = Burrow_lmdb.dbi
(** One of the named tables in the file. *)

(**/**)

type durability = Url.durability = Full | Relaxed | No_sync
(** See {!Url.durability}. *)

exception Full_disk
(** Neither the disk nor the map has room. Nothing of the write remains, and reading goes on. *)

exception Disk_failed of string
(** The disk did not take what was written, and nobody knows what it has of it. Reading goes on, but no more is written until the
    database is opened anew, by all who have it open. It goes back to the last state then that is on the disk.

    So of a write that raises this it is not said that it has not happened: if it was only waiting for the disk, it can be read, and may
    be there or not when the database is opened anew. What comes after it is refused, and never happens. *)

exception Damaged
(** A part of the file that was needed is not as it was written: a disk or another program has changed it. Nothing of a write remains then, and
    what does not need this part goes on. *)

(**/**)

val no_file_to_open : int -> bool
(** Of a [Burrow_lmdb.Error]: whether it says that no more files can be open, which passes. *)

val directory : ?sync:bool -> string -> string
(** Makes it if it is not there, and gives its real path. Raises [Sys_error] if it cannot be made.
    @param sync waits until it is on the disk *)

exception Other_format of string

val open_ : ?map_size:int -> ?max_dbs:int -> ?durability:durability -> string -> t
(** [map_size], in bytes, is the most the file can grow to, 64 terabytes unless given. It costs nothing before the file does. Raises
    [Sys_error] if the files cannot be opened.
    @raise Other_format if there is a file that Burrow has not made *)

val refuse_format : t -> string -> 'a
(** @raise Other_format with the directory, and what is said of it *)

exception Closed

val is_of_parent : t -> bool
(** This process was forked since it was opened. Then all raise {!Closed} here, and the parent goes on with it. *)

val close : t -> unit
(** Waits for those who are reading, in whatever domain. What {!begin_read} began ends. After it all raise {!Closed}.
    Unless it is [No_sync], what was written comes to the disk first.
    @raise Disk_failed if it did not; it is closed all the same *)

val destroy : t -> next:int -> bool
(** {!close}, and its files are deleted. [false], and they stay, if another process has them open, or somebody has written since
    the next transaction was to have the number [next]. *)

val sync : t -> unit
(** Waits until all that was written, by whomever, is on the disk. *)

val confirm : t -> int -> unit
(** What the transaction with this number has to wait for once it is committed: for the disk if this is [Full], and else for
    nothing. All who wait at a time wait for the same. *)

val is_saved : t -> int -> bool
(** Whether that transaction is on the disk already, as far as somebody has waited for it and this is [Relaxed]. *)

val is_there : t -> int -> unit
(** It is on the disk, and nobody has to wait for it any more. *)

val durability : t -> durability

val dir : t -> string
(** Named from the root on, without links. *)

val saving : t -> bool
(** Whether somebody waits for the disk as each write does, which is so with [Full] only. *)

(** {2 Several processes}

    [Others] hears of what other processes write, and {!Oplog} gives it a time. *)

val newest : t -> int
(** The number of the last transaction that wrote something, in whatever process. *)

val is_coming : t -> bool
(** Another process is about to change this database together with others, and may have changed those already. It is over in a moment. *)

val bell : t -> Unix.file_descr
(** Can be read from once another process has written something, after this one said that it would {!listen}. To be closed. *)

val listen : t -> unit
(** For the next time only. What is new already is to be looked for after this. *)

val ring : t -> unit
(** After a commit, for other processes that listen. If there are none it costs nothing. *)

val give_time : t -> Clock.time
(** What a transaction writes that is about to be committed has to have a later time than this. *)

val settle : t -> Clock.time -> bool
(** What is written from now on, by any process, has a later time than this. [false] if a time was given already, perhaps an
    earlier one, to something that is not committed yet. *)

val backup : t -> dir:string -> compact:bool -> unit
(** A copy of the state of this moment into [dir], while others read and write. Raises [Sys_error] if there is a database already. *)

val held : unit -> int
(** The bytes that queries in this domain hold outside of OCaml's heap, in whatever database: for their groups, and to sort. *)

(**/**)

type usage = {
  used_bytes : int64;  (** what the file has grown to *)
  free_bytes : int64;  (** how much of that was freed, and is written to again before the file grows on *)
  map_bytes : int64;  (** the most that it can grow to *)
  disk_bytes : int64;  (** all that the disk has, on which it lies *)
  disk_free_bytes : int64;
}

(**/**)

val usage : t -> usage

(** {2 Transactions} *)

val read : t -> ([ `R ] txn -> 'a) -> 'a

val begin_read : ?wait:bool -> t -> [ `R ] txn
(** One that goes on until {!end_read}. The pages that it sees are not used again before.
    @param wait for a place if 1024 transactions read already, which is so unless said otherwise, and for half a minute
    @raise Query.Refused.Refused (365) if there was none in this time *)

val go_on : t -> [ `R ] txn -> ([ `R ] txn -> 'a) -> 'a
(** To read in it, which {!close} waits for. Many can do that at once: what one of them opens is closed when that one is through. *)

val stay : t -> unit -> unit
(** The same for what is not one function: {!close} waits until the one is called that comes back. *)

val end_read : t -> [ `R ] txn -> unit
(** Who is in the middle of something in it comes to the end of that. Of one that is over already, it is nothing. *)

val using : _ txn -> (unit -> 'a) -> 'a
(** For each question in one that goes on after it. A scan stays where it is once there is enough, and the memory of all these is given back as soon as nobody
    is in the middle of something. *)

val ask : _ txn -> (unit -> 'a) -> 'a
(** The same for one that reads. Many can do that at once. *)

val change : _ txn -> (unit -> 'a) -> 'a
(** The same for one that writes, beside whom there is nobody else. Raises [Invalid_argument], as {!ask} does, if somebody is in the middle of something that
    does not go with it. *)

val aside : _ txn -> (unit -> 'a) -> 'a
(** For what a {!change} calls itself while it holds nothing that lies in the pages: this may {!ask}, and nobody else writes meanwhile. *)

val in_turn : _ txn -> (unit -> 'a) -> 'a
(** For what is a {!change} as a whole, and is made of several, one after the other. *)

val check_alone : _ txn -> unit
(** Nobody is in the middle of either. Raises [Invalid_argument] otherwise. *)

val is_used : _ txn -> bool
(** Somebody is in the middle of something. *)

val is_over : _ txn -> bool
(** It must not be used any more: what it is made of can be another one by now. *)

val id : _ txn -> int
(** The number of a write transaction, or of the last one a reader sees. *)

(** One commit, and one wait for the disk, serves many writes: each can have a [child] that succeeds or fails alone. Only one
    write transaction can be open, and beginning a second in the same thread waits for ever. *)

val begin_write : t -> [ `W ] txn
val child : [ `W ] txn -> [ `W ] txn
val commit_child : [ `W ] txn -> into:[ `W ] txn -> unit

val writes : _ txn -> int
(** How many there have been, tried ones included. *)

val spoil : [ `W ] txn -> exn -> unit
(** Something has ended with this in the middle, and a part of it is written. *)

val check_whole : _ txn -> unit
(** To be called before anything else is done with it, and before it is committed. It raises the first one that {!spoil} was told of. *)

val commit : [ `W ] txn -> int
(** From now on everybody sees it, but see {!confirm}. Gives its number, or 0 if it wrote nothing and leaves it to the next. *)

val decide : (t * [ `W ] txn) list -> bool
(** What these have written, each into a database of its own, is there from now on in all of them, whatever becomes of this process, or in none if it raises.
    A power failure leaves it in all of them or in none, too: so if one of them has it on the disk, it {!is_there} in all. What is left to do is to
    {!commit} each. Who reads meanwhile sees some of them as they were.

    If this is true they are on several disks. One of them may be opened one day while the disk of another one is not there, so then each {!is_there} only when it
    has this on its own disk. *)

val abort : [ `W ] txn -> unit
(** As {!end_read}. *)

val write : t -> ([ `W ] txn -> 'a) -> 'a
(** One that is committed at the end, or aborted if [f] raises. *)

val draft : t -> [ `R ] txn -> [ `W ] txn
(** One that writes on from the state of a reader, however old that is, for itself alone: nobody else sees anything of it, it waits for nobody,
    and there can be any number of them. What it writes stays in memory, so it is refused (388) if that is more than a gigabyte. It is to be
    ended with {!abort}, before the reader is. *)

val drafted : _ txn -> int
(** The bytes of memory that it has for that. *)

(** {2 Tables} *)

val db : [ `W ] txn -> string -> db
(** Creates the table if need be. Once the transaction is committed every other can use it; if it is not, none can.
    @raise Query.Refused.Refused (264) if there are as many as [max_dbs] says, which {!existing} can say of a file that was opened with more *)

val existing : _ txn -> string -> db option
(** In one that reads it is good for this one only, unless that shares it. Only one at a time in this process may ask for tables, and only one that
    {!knows_tables}. *)

val share_tables : _ txn -> unit
(** Every transaction that begins after this can use the tables that this one has found to exist. *)

val give_up_tables : [ `R ] txn -> unit
(** What it has found and not shared is given up at its end, or with this. It is before another one may ask for tables, and nothing more is read in it. *)

val knows_tables : _ txn -> bool
(** Whether it can use all that were ever opened here, for none was since it began. *)

val entries : _ txn -> db -> int

val some : _ txn -> db -> int -> string list option
(** So many different keys by chance, each as likely as any other one, more or less, and in no order. It takes a few microseconds for each, however large the
    table is. [None] if they are hard to find, for there are few others. *)

val bytes : _ txn -> db -> int
(** What its pages take in the file. *)

val get : _ txn -> db -> string -> string option
val put : [ `W ] txn -> db -> string -> string -> unit

val add : [ `W ] txn -> db -> string -> string -> bool
(** [false] if the key is there already; nothing is written then. *)

val del : [ `W ] txn -> db -> string -> bool
val clear : [ `W ] txn -> db -> unit

val numbered : int -> string
(** Eight bytes. As keys they are in the order of the numbers, if none is negative. *)

val number : ?at:int -> string -> int
(** The other way, from byte [at] on. It is {!Damaged} if there are no eight. *)

(** Many entries at a time. What [Filling] does with files goes on in another thread, next to the database. *)

val put_aside : t -> Filling.t -> unit
val arrange : t -> Filling.t -> unit

val fill : [ `W ] txn -> db -> Filling.t -> unique:bool -> Filling.next
(** [Filling.put]. *)

val put_down : _ txn -> db -> Filling.t -> unit
(** [Filling.put_down]. Only what writes can have anything to put down. *)

(** An index of columns, see {!Burrow_raw.Blocks}. *)

val notes : _ txn -> db -> int
val asking : _ txn -> db -> fields:int -> int array
val pack : [ `W ] txn -> db -> Blocks.t -> most:int -> bool
val gather : _ txn -> Blocks.t -> documents:db -> string -> bool
val put_blocks : [ `W ] txn -> db -> Blocks.t -> bool
val check_blocks : _ txn -> db -> Blocks.t -> documents:db -> string -> Blocks.findings

val columns : _ txn -> index:db -> documents:db -> Calculate.t -> int array -> int
(** [Calculate.columns]. *)

type range = Scan.range = { lo : string; hi : string option }
(** The keys from [lo] up to and without [hi]. *)

val everything : range

val entries_of : _ txn -> db -> ?rev:bool -> ?most:int -> range -> (string * string) Seq.t
(** In the order of the keys, or backwards, and to be consumed while the transaction lasts. What is written meanwhile is found if
    it comes later. *)

(** {2 Documents where they lie}

    Until the transaction ends or writes, whichever is first. *)

val find : _ txn -> db -> string -> Raw.t option

val first : ?rev:bool -> _ txn -> db -> Raw.t option
(** By its key, or with [rev] the last. *)

val estimate : _ txn -> db -> range -> int
(** See [Scan.estimate]. A [scan] of this range, the very same value, begins where this has been if nothing was estimated or written in between. *)

val scan : _ txn -> records:db -> ?how:Scan.how -> ?at_once:int -> ?ending:(Scan.t -> unit) -> Scan.part list -> Scan.t * (unit -> unit)
(** See [Scan.open_]. It is closed with the transaction, or before that with the function; [ending] may look at it once more then. *)

val keyed : _ txn -> records:db -> ?entries:db -> pace:(unit -> unit) -> most:int -> goes_on:(int -> bool) -> string array -> Raw.t list array
(** See [Keyed.find]. *)

val nearest :
  _ txn -> records:db -> at_once:int -> ?ending:(Near.t -> unit) -> Near.way -> Query.Geo.centre -> Near.t * (unit -> unit)
(** See [Near.open_], and [scan] for the end of it. *)

val walk : _ txn -> db -> ?at_once:int -> ?rev:bool -> ?certain:bool -> range -> Scan.t * (unit -> unit)
(** One range of one table. Only if it is not [certain] does a selector have a say. *)

val between : was:[ `R ] txn * db option -> now:_ txn * db option -> Between.t option
(** What is not the same in both, the second of which can be a {!draft} of the first. *)

val hold : _ txn -> (unit -> unit) -> unit -> unit
(** The same for anything else that has to be released: what it is given is called once. *)

val briefly : _ txn -> (unit -> 'a) -> 'a
(** Closes at its end what was opened in it, whether that was read to its own end or not. If somebody else is in the middle of something ({!using}), that is
    left to the last of them. *)
