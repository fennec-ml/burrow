(** How results go out: some at once, and the rest when the client asks for more. *)

open Burrow

val first : Ask.t -> ns:string -> ?by:string -> ?only:bool -> ?no_timeout:bool -> docs:int -> Cursors.source -> Answer.t
(** The first documents, and a cursor if there are more.
    @param by the command that does it, where that is another one than was asked for
    @param only there is to be no cursor *)

val made : Ask.t -> ns:string -> Bson.t list -> Answer.t
(** What a pipeline has computed as a whole, in batches as the command's [cursor] option says. *)

val listed : Ask.t -> ns:string -> Bson.t list -> Answer.t
(** The same for a list, where the last batch says that it is the last also if it is full. *)

val none : string -> Answer.t
(** For what does not exist, by its name. *)

val during : ?understood:(unit -> unit) -> string -> (unit -> 'a) -> 'a
(** What goes wrong in a function is refused as MongoDB does it with what was understood and could not be done: ["Executor error during
    find command: shop.orders :: caused by :: …"].
    @param understood finds out whether it was. It is called after an error, and refuses what could not be done with any documents *)

val command : string -> string -> string
(** What {!during} is told of this command on this collection. *)

val pipeline : Ask.t -> string -> string
(** The same for stages, whatever command they were made of. *)

val usual : int
(** How many documents there are in a first batch if the client does not say. *)

val of_cursor_option : Ask.t -> int
val most_bytes : int

(** {1 Commands} *)

val more : (string * Fields.kind) list
val get_more : Ask.t -> Answer.t
val kill : (string * Fields.kind) list
val kill_cursors : Ask.t -> Answer.t

val next : Ask.t -> Cursors.source -> docs:int -> wait:float -> Codec.part * bool * (string * Codec.part) list
