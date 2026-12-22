(* The binding to libmongoc. Everything but [open_] and [begin_] waits for the network. *)

type pool
type line

type outcome = { whose : int; code : int; why : string; answer : string }
(* 0 for no error, 1 for the server's, 2 for one on the way there *)

type kind = Plain | Read | Write
(* what libmongoc may send again, if the connection broke *)

external init : unit -> unit = "burrow_mongoc_init"
external open_ : string -> pool = "burrow_mongoc_open"
external close : pool -> unit = "burrow_mongoc_close"
external command : pool -> kind -> string -> string -> outcome = "burrow_mongoc_command"
external line : pool -> line = "burrow_mongoc_line"
external hang_up : pool -> line -> unit = "burrow_mongoc_hang_up"
external line_command : line -> kind -> string -> string -> outcome = "burrow_mongoc_line_command"
external begin_ : line -> unit = "burrow_mongoc_begin"
external commit : line -> outcome = "burrow_mongoc_commit"
external abort : line -> unit = "burrow_mongoc_abort"
