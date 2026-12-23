(** Keys and values on disk, in LMDB: any number of readers, each with the state as it was when it began, and one writer. *)

type t

type +'m txn constraint 'm = [< `R | `W ]

type db = Burrow_lmdb.dbi
(** One of the named tables in the file. *)

type durability = Url.durability = Full | Relaxed | No_sync

exception Full_disk
(** Neither the disk nor the map has room. Nothing of the write remains, and reading and deleting go on. *)

exception Disk_failed of string
(** The disk did not take what was written, and nobody knows what it has of it. Reading goes on, but no more is written until the
    database is opened anew, by all who have it open. It goes back to the last state then that is on the disk. *)

val directory : ?sync:bool -> string -> string
(** Makes it if it is not there, and gives its real path.
    @param sync waits until it is on the disk *)

val open_ : ?map_size:int -> ?max_dbs:int -> ?durability:durability -> string -> t
(** [map_size], in bytes, is the most the file can grow to: address space, not memory or disk. A terabyte unless given. *)

val close : t -> unit
(** Unless it is [No_sync], after all that was written has come to the disk.
    @raise Disk_failed if it did not; it is closed all the same *)

val sync : t -> unit
(** Waits until all that was written, by whomever, is on the disk. *)

val confirm : t -> int -> unit
(** What the transaction with this number has to wait for once it is committed: for the disk if this is [Full], and else for
    nothing. All who wait at a time wait for the same. *)

val durability : t -> durability

val saving : t -> bool
(** Whether somebody waits for the disk. *)

(** {2 Several processes}

    {!Others} hears of what other processes write, and {!Oplog} gives it a time. *)

val newest : t -> int
(** The number of the last transaction that wrote something, in whatever process. *)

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
(** A copy of the state of this moment into [dir], while others read and write. *)

type usage = { used_bytes : int64; map_bytes : int64 }

val usage : t -> usage

(** {2 Transactions} *)

val read : t -> ([ `R ] txn -> 'a) -> 'a

val begin_read : t -> [ `R ] txn
(** One that goes on until {!end_read}. The pages that it sees are not used again before. *)

val end_read : t -> [ `R ] txn -> unit

val id : _ txn -> int
(** The number of a write transaction, or of the last one a reader sees. *)

(** One commit, and one wait for the disk, serves many writes: each can have a [child] that succeeds or fails alone. Only one
    write transaction can be open, and beginning a second in the same thread waits for ever. *)

val begin_write : t -> [ `W ] txn
val child : [ `W ] txn -> [ `W ] txn
val commit_child : [ `W ] txn -> into:[ `W ] txn -> unit

val writes : _ txn -> int
(** How many there have been, tried ones included. *)

val commit : [ `W ] txn -> int
(** From now on everybody sees it, but see {!confirm}. Gives its number, or 0 if it wrote nothing and leaves it to the next. *)

val abort : [ `W ] txn -> unit

(** {2 Tables} *)

val db : [ `W ] txn -> string -> db
(** Creates the table if need be. Once the transaction is committed every other can use it; if it is not, none can. *)

val existing : _ txn -> string -> db option
val entries : _ txn -> db -> int

val bytes : _ txn -> db -> int
(** What its pages take in the file. *)

val get : _ txn -> db -> string -> string option
val put : [ `W ] txn -> db -> string -> string -> unit

val add : [ `W ] txn -> db -> string -> string -> bool
(** [false] if the key is there already; nothing is written then. *)

val del : [ `W ] txn -> db -> string -> bool
val clear : [ `W ] txn -> db -> unit

type range = Scan.range = { lo : string; hi : string option }
(** The keys from [lo] up to and without [hi]. *)

val everything : range

val entries_of : _ txn -> db -> ?rev:bool -> ?most:int -> range -> (string * string) Seq.t
(** In the order of the keys, or backwards. To be consumed once, while the transaction lasts, and to its end if many are begun: only
    there it closes its cursor. *)

(** {2 Documents where they lie}

    Until the transaction ends or writes, whichever is first. *)

val find : _ txn -> db -> string -> Raw.t option

val first : ?rev:bool -> _ txn -> db -> Raw.t option
(** By its key, or with [rev] the last. *)

val estimate : _ txn -> db -> range -> int
(** See {!Scan.estimate}. *)

val scan : _ txn -> records:db -> ?how:Scan.how -> ?at_once:int -> Scan.part list -> Scan.t * (unit -> unit)
(** See {!Scan.open_}. It is closed with the transaction, or before that with the function. *)

val walk : _ txn -> db -> ?at_once:int -> ?rev:bool -> range -> Scan.t * (unit -> unit)
(** One range of one table. *)

val between : [ `R ] txn -> now:[ `R ] txn -> db -> (Between.t * (unit -> unit)) option
(** What is not the same in both. It is closed with the first of them, or before that with the function. *)

val hold : _ txn -> (unit -> unit) -> unit -> unit
(** The same for anything else that has to be released: what it is given is called once. *)
