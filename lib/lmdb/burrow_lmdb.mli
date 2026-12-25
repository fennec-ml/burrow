(** The binding to LMDB, and to what is added to it here. It is unsafe: a handle that is used after its end crashes the program.
    [Store] of the engine is what makes that impossible; nothing else uses this.

    Keys and values are copied on their way in and out. What can take long lets the other threads run meanwhile. *)

exception Error of int * string
(** LMDB's number, or the system's, and the text for it. *)

exception Damaged
(** The file is not as LMDB leaves it: a disk or another program has changed it. *)

val no_lmdb : int
val other_lmdb : int
val map_full : int
val tables_full : int
val readers_full : int

val transaction_full : int
(** A {!draft} has written into more pages than it can have. If they are too large together it is [map_full]. *)

type env
type txn
type dbi

external env_open : string -> map_size:int -> max_dbs:int -> max_readers:int -> syncs:bool -> env = "burrow_env_open"
(** The file can grow to [map_size] bytes, and takes the addresses for them as it does. If it [syncs], what is written comes to
    the disk within a tenth of a second, and a power failure leads back to a state that was there. *)

external env_close : env -> unit = "burrow_env_close"
(** Also when it raises: then what was written last did not come to the disk. *)

external env_destroy : env -> next:int -> bool = "burrow_env_destroy"
(** Closes it, and deletes its files unless another process has them open, or somebody has written since the next transaction
    was to have the number [next]. *)

external newest : env -> int = "burrow_env_newest"
(** The number of the last transaction that wrote something. *)

external coming : env -> bool = "burrow_env_coming" [@@noalloc]
(** Another process is about to {!prepare} or to commit one of several databases here, and the others may be further. That is over in a moment. *)

external wait : env -> int -> unit = "burrow_env_wait"
(** Until this transaction is on the disk, and all before it. *)

external env_copy : env -> string -> compact:bool -> unit = "burrow_env_copy"
(** Into an existing directory, without holding up a writer. *)

external env_usage : env -> int64 * int64 * int64 * int64 = "burrow_env_usage"
(** The bytes in use and the most there can be, and of the disk all and those that are free. *)

external sync_names : string -> unit = "burrow_sync_names"
(** Until the names of the files in a directory are on the disk. *)

external bell : env -> Unix.file_descr = "burrow_bell_queue"
(** Can be read from once another process has written something, after this one said that it would {!listen}. To be closed. *)

external heard : Unix.file_descr -> unit = "burrow_bell_empty" [@@noalloc]

external listen : env -> unit = "burrow_bell_await" [@@noalloc]
(** For the next time only. What is new already is to be looked for after this. *)

external ring : env -> unit = "burrow_bell_sound" [@@noalloc]
(** After a commit. It costs nothing if no other process listens. *)

external give_time : env -> int = "burrow_time_begin" [@@noalloc]
(** Shortly before a commit: the time of what is written has to be later than the result. *)

external settle : env -> int -> bool = "burrow_time_seen" [@@noalloc]
(** What is written from now on, by any process, has a later time than this. [false] if a time was given already, perhaps an
    earlier one, to something that is not committed yet. *)

external read : env -> txn = "burrow_txn_read"

external reset : txn -> unit = "burrow_txn_reset"
(** Ends a transaction that reads, and keeps it for {!renew}, which is several times cheaper than a new one. *)

external renew : env -> txn -> unit = "burrow_txn_renew"

external write : env -> txn option = "burrow_txn_write"
(** [None] if it would have to wait: for another process that writes, or for the disk. *)

external write_waiting : env -> txn = "burrow_txn_write_waiting"
external child : txn -> txn = "burrow_txn_child"

external draft : env -> txn -> txn = "burrow_txn_draft"
(** One that writes on from the state that this other one reads, which has to go on until it is over. Nobody else sees anything of
    what it writes, it waits for nobody, and it can only be aborted. *)

external drafted : txn -> int = "burrow_txn_drafted" [@@noalloc]
(** The bytes of memory that it has for what it has written. *)

external prepare : txn array -> string -> bool = "burrow_txn_prepare"
(** What these have written, each into another database, is there from now on in all of them, or in none if this raises: then all are over. What is left is
    to {!commit} them one after the other, and if this process is killed before it could, another one does. A power failure leaves it in all of those that
    are to be safe from that, or in none. The name must not be that of any other commit, ever. Says whether they are on several disks. *)

external commit : txn -> int = "burrow_txn_commit"
(** Its number, or 0 if it wrote nothing: then the next one has that number. The disk is not waited for. *)

external commit_child : txn -> unit = "burrow_txn_commit_child"

external abort : txn -> unit = "burrow_txn_abort"

external id : txn -> int = "burrow_txn_id"
(** Of a write transaction its own number, one more than the last; of a read transaction that of the last it sees. *)

external dbi_open : txn -> string -> create:bool -> dbi option = "burrow_dbi_open"
(** Good for every transaction that begins once this one is committed, or has {!share}d it, and for none otherwise. One that does not {!knows_all} can open
    none. *)

external share : txn -> unit = "burrow_share" [@@noalloc]
(** The tables that it has opened, which are on the disk already. *)

external knows_all : txn -> bool = "burrow_knows_all" [@@noalloc]
(** Whether no table was opened by another one since it began. *)

external clear : txn -> dbi -> unit = "burrow_clear"
external entries : txn -> dbi -> int = "burrow_entries"

external by_chance : txn -> dbi -> int -> (string * int) option = "burrow_by_chance"
(** The key to which this number leads down the tree, and how many there would be if all pages were as full as those on the way: the more, the less often is
    this one found. *)

external bytes : txn -> dbi -> int = "burrow_bytes"

external free_bytes : txn -> int = "burrow_free_bytes"
(** Of the file, as far as this transaction knows, which has to be one that reads. *)

external put : txn -> dbi -> string -> string -> unit = "burrow_put"

external add : txn -> dbi -> string -> string -> bool = "burrow_add"
(** [false], and nothing written, if the key is there already. *)

external get : txn -> dbi -> string -> string option = "burrow_get"
external del : txn -> dbi -> string -> bool = "burrow_del"

