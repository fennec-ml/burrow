exception Error of int * string
exception Damaged

let () =
  Callback.register_exception "burrow_lmdb_error" (Error (0, ""));
  Callback.register_exception "burrow_lmdb_damaged" Damaged

type env = nativeint
type txn = nativeint
type dbi = int

external env_open : string -> map_size:int -> max_dbs:int -> max_readers:int -> syncs:bool -> env = "burrow_env_open"
external env_close : env -> unit = "burrow_env_close"
external env_destroy : env -> next:int -> bool = "burrow_env_destroy"
external newest : env -> int = "burrow_env_newest"
external coming : env -> bool = "burrow_env_coming" [@@noalloc]
external wait : env -> int -> unit = "burrow_env_wait"
external env_copy : env -> string -> compact:bool -> unit = "burrow_env_copy"
external env_usage : env -> int64 * int64 * int64 * int64 = "burrow_env_usage"
external sync_names : string -> unit = "burrow_sync_names"
external bell : env -> Unix.file_descr = "burrow_bell_queue"
external heard : Unix.file_descr -> unit = "burrow_bell_empty" [@@noalloc]
external listen : env -> unit = "burrow_bell_await" [@@noalloc]
external ring : env -> unit = "burrow_bell_sound" [@@noalloc]
external give_time : env -> int = "burrow_time_begin" [@@noalloc]
external settle : env -> int -> bool = "burrow_time_seen" [@@noalloc]
external read : env -> txn = "burrow_txn_read"
external renew : env -> txn -> unit = "burrow_txn_renew"
external reset : txn -> unit = "burrow_txn_reset"
external write : env -> txn option = "burrow_txn_write"
external write_waiting : env -> txn = "burrow_txn_write_waiting"
external child : txn -> txn = "burrow_txn_child"
external draft : env -> txn -> txn = "burrow_txn_draft"
external drafted : txn -> int = "burrow_txn_drafted" [@@noalloc]
external prepare : txn array -> string -> bool = "burrow_txn_prepare"
external commit : txn -> int = "burrow_txn_commit"
external commit_child : txn -> unit = "burrow_txn_commit_child"
external abort : txn -> unit = "burrow_txn_abort"
external id : txn -> int = "burrow_txn_id"
external dbi_open : txn -> string -> create:bool -> dbi option = "burrow_dbi_open"
external share : txn -> unit = "burrow_share" [@@noalloc]
external knows_all : txn -> bool = "burrow_knows_all" [@@noalloc]
external clear : txn -> dbi -> unit = "burrow_clear"
external entries : txn -> dbi -> int = "burrow_entries"
external by_chance : txn -> dbi -> int -> (string * int) option = "burrow_by_chance"
external bytes : txn -> dbi -> int = "burrow_bytes"
external free_bytes : txn -> int = "burrow_free_bytes"
external put : txn -> dbi -> string -> string -> unit = "burrow_put"
external add : txn -> dbi -> string -> string -> bool = "burrow_add"
external get : txn -> dbi -> string -> string option = "burrow_get"
external del : txn -> dbi -> string -> bool = "burrow_del"

let other_lmdb = -30794
let no_lmdb = -30793
let map_full = -30792
let tables_full = -30791
let readers_full = -30790
let transaction_full = -30788
