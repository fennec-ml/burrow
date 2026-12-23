(** How results go out: some at once, and the rest when the client asks for more. *)

open Burrow

val first : Ask.t -> ns:string -> ?only:bool -> ?no_timeout:bool -> docs:int -> Cursors.source -> Answer.t
(** The first documents, and a cursor if there are more.
    @param only there is to be no cursor *)

val all : Ask.t -> ns:string -> Bson.t list -> Answer.t
(** What was computed as a whole, in batches as the command's [cursor] option says. *)

val none : string -> Answer.t
(** For what does not exist, by its name. *)

val during : ?read:(unit -> unit) -> string -> (unit -> 'a) -> 'a
(** What goes wrong in a function is refused as MongoDB does it with what was understood and could not be done: ["Executor error during
    find command: shop.orders :: caused by :: …"].
    @param read for a function that reads the command as well: does only that. It is called if something went wrong, to know when. *)

val usual : int
(** How many documents there are in a first batch if the client does not say. *)

val of_cursor_option : Ask.t -> int
val most_bytes : int
val cut : docs:int -> string list -> string list * string list

(** {1 Commands} *)

val more : (string * Fields.kind) list
val get_more : Ask.t -> Answer.t
val kill : (string * Fields.kind) list
val kill_cursors : Ask.t -> Answer.t

val next : Ask.t -> Cursors.source -> docs:int -> wait:float -> string list * bool * (string * Codec.part) list
