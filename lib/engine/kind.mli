(** What kind of collection one is. MongoDB has these besides the ordinary ones, and the options of [create] say which.

    {[
      Engine.create_collection db (Engine.collection db "log") ~kind:(Kind.capped 1_000_000) ();
      Engine.create_collection db (Engine.collection db "adults") ~kind:(Kind.view ~on:"people" [ of_age ]) ()
    ]} *)

type view = { on : string;  (** a collection, or another view *) pipeline : Bson.t list }
type capped = { size : int;  (** the bytes of all documents *) most : int option }

type clustered = { name : string; expire_after : int option  (** the seconds after the date in [_id] *) }
(** By [_id], as Burrow keeps all of them. *)

(** How long the time is that measurements are kept together for. *)
type span = Seconds | Minutes | Hours | Every of int  (** so many seconds *)

type series = { time : string; meta : string option; span : span; expire_after : int option  (** the seconds after the time *) }

type t = private Ordinary | View of view | Capped of capped | Clustered of clustered | Series of series

val profile : string
(** The name ["system.profile"]. What has been done to the others is written down there. Its documents have no [_id], as those of
    MongoDB, and nothing in the log tells of them. *)

(** {2 Making one}

    @raise Query.Refused.Refused for what MongoDB refuses in itself, but not for what it depends on, as the collections that a
    pipeline reads *)

val ordinary : t
val view : on:string -> Bson.t list -> t

val capped : ?most:int -> int -> t
(** The oldest documents go as soon as there are more bytes or documents. *)

val clustered : ?name:string -> ?expire_after:int -> unit -> t
val series : ?meta:string -> ?span:span -> ?expire_after:int -> string -> t
(** Of measurements that have their time in this field, and what was measured in [meta]. If they have that, there is an index on both
    from the beginning. *)

val is_series : t -> bool

val span : ?granularity:string -> ?every:int -> ?rounding:int -> unit -> span
(** By MongoDB's name, or in seconds, which have to be given twice there. *)

val seconds : span -> int

val rounding : span -> int
(** To a multiple of so many seconds the time is rounded down with which a bucket begins. *)

(** {2 As MongoDB writes them} *)

val options : t -> (string * Bson.t) list
(** Of [create], as [listCollections] gives them. *)

val of_options : Bson.t -> t
(** From an object that may have other options too. *)

val series_of : Bson.t -> t
(** From the option [timeseries], [{timeField, metaField, granularity}].
    @raise Query.Refused.Refused as {!val:series} and {!val:span} do *)

val measured : series -> Bson.t
(** And that option of one. *)

val changed : t -> Bson.t -> t
(** With the options of [collMod], which are other ones: [{cappedSize, cappedMax}], [{viewOn, pipeline}], [{expireAfterSeconds}] and
    [{timeseries}].
    @raise Query.Refused.Refused *)
