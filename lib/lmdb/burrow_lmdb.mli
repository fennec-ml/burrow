(** The binding to LMDB, and the only unsafe code here: a handle that is used after its end crashes the program. [Store] of
    the engine is what makes that impossible; nothing else uses this.

    Keys and values are copied on their way in and out. *)

exception Error of int * string
(** LMDB's number and its text for it. *)

val map_full : int

type env
type txn
type cursor
type dbi

val no_meta_sync : int
val no_sync : int
val no_tls : int
(** A read transaction belongs to no thread. *)

external env_open : string -> flags:int -> map_size:int64 -> max_dbs:int -> max_readers:int -> env = "burrow_env_open"
(** Takes half of [map_size] again and again where the system does not give so much address space. *)

external env_close : env -> unit = "burrow_env_close"
external env_sync : env -> unit = "burrow_env_sync"

external env_copy : env -> string -> compact:bool -> unit = "burrow_env_copy"
(** Into an existing directory, without holding up a writer. *)

external env_usage : env -> int64 * int64 = "burrow_env_usage"
(** The bytes in use and the most there can be. *)

external txn_begin : env -> read_only:bool -> txn = "burrow_txn_begin"
external txn_begin_child : txn -> txn = "burrow_txn_begin_child"
external txn_commit : txn -> unit = "burrow_txn_commit"

external txn_commit_blocking : txn -> unit = "burrow_txn_commit_blocking"
(** Lets the other threads run meanwhile. *)

external txn_abort : txn -> unit = "burrow_txn_abort"

external txn_reset : txn -> unit = "burrow_txn_reset"
(** Ends a read transaction and keeps it for {!txn_renew}, which is several times cheaper than a new one. *)

external txn_renew : txn -> unit = "burrow_txn_renew"

external txn_id : txn -> int = "burrow_txn_id"
(** Of a write transaction its own number, one more than the last; of a read transaction that of the last it sees. *)

external dbi_open : txn -> string -> create:bool -> dbi option = "burrow_dbi_open"
(** Good for every transaction once this one is committed, and for none if it is not. *)

external clear : txn -> dbi -> unit = "burrow_clear"
external entries : txn -> dbi -> int = "burrow_entries"
external bytes : txn -> dbi -> int = "burrow_bytes"
external put : txn -> dbi -> string -> string -> unit = "burrow_put"

external add : txn -> dbi -> string -> string -> bool = "burrow_add"
(** [false], and nothing written, if the key is there already. *)

external get : txn -> dbi -> string -> string option = "burrow_get"
external del : txn -> dbi -> string -> bool = "burrow_del"

external count : txn -> dbi -> lo:string -> hi:string option -> most:int -> int = "burrow_count"
(** The keys from [lo] up to and without [hi], but no more than [most]. *)

external cursor_open : txn -> dbi -> cursor = "burrow_cursor_open"
external cursor_close : cursor -> unit = "burrow_cursor_close"

external cursor_from : cursor -> string -> (string * string) option = "burrow_cursor_from"
(** The first entry that is not before the key. *)

external cursor_before : cursor -> string option -> (string * string) option = "burrow_cursor_before"
(** The last entry before the key, or of all. *)

external cursor_next : cursor -> (string * string) option = "burrow_cursor_next"
external cursor_prev : cursor -> (string * string) option = "burrow_cursor_prev"
