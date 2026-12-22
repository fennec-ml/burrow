exception Error of int * string

let () = Callback.register_exception "burrow_lmdb_error" (Error (0, ""))

type env = nativeint
type txn = nativeint
type cursor = nativeint
type dbi = int

external env_open : string -> flags:int -> map_size:int64 -> max_dbs:int -> max_readers:int -> env = "burrow_env_open"
external env_close : env -> unit = "burrow_env_close"
external env_sync : env -> unit = "burrow_env_sync"
external env_copy : env -> string -> compact:bool -> unit = "burrow_env_copy"
external env_usage : env -> int64 * int64 = "burrow_env_usage"
external txn_begin : env -> read_only:bool -> txn = "burrow_txn_begin"
external txn_begin_child : txn -> txn = "burrow_txn_begin_child"
external txn_commit : txn -> unit = "burrow_txn_commit"
external txn_commit_blocking : txn -> unit = "burrow_txn_commit_blocking"
external txn_abort : txn -> unit = "burrow_txn_abort"
external txn_reset : txn -> unit = "burrow_txn_reset"
external txn_renew : txn -> unit = "burrow_txn_renew"
external txn_id : txn -> int = "burrow_txn_id"
external dbi_open : txn -> string -> create:bool -> dbi option = "burrow_dbi_open"
external clear : txn -> dbi -> unit = "burrow_clear"
external entries : txn -> dbi -> int = "burrow_entries"
external bytes : txn -> dbi -> int = "burrow_bytes"
external put : txn -> dbi -> string -> string -> unit = "burrow_put"
external add : txn -> dbi -> string -> string -> bool = "burrow_add"
external get : txn -> dbi -> string -> string option = "burrow_get"
external del : txn -> dbi -> string -> bool = "burrow_del"
external count : txn -> dbi -> lo:string -> hi:string option -> most:int -> int = "burrow_count"
external cursor_open : txn -> dbi -> cursor = "burrow_cursor_open"
external cursor_close : cursor -> unit = "burrow_cursor_close"
external cursor_from : cursor -> string -> (string * string) option = "burrow_cursor_from"
external cursor_before : cursor -> string option -> (string * string) option = "burrow_cursor_before"
external cursor_next : cursor -> (string * string) option = "burrow_cursor_next"
external cursor_prev : cursor -> (string * string) option = "burrow_cursor_prev"

let no_meta_sync = 0x40000
let no_sync = 0x10000
let no_tls = 0x200000
let map_full = -30792
