(** Results that a client fetches in parts. *)

open Burrow

type piped = {
  from : Engine.cursor;
  through : Query.Aggregate.t;
  mutable coming : Bson.t list;  (** those that were read and have not gone through yet *)
  mutable over : Bson.t list;  (** what was made of the last one that has, beyond the last batch *)
  mutable wrong : exn option;  (** and the mistake that is behind these *)
}

type source =
  | Found of { from : Engine.cursor; mutable most : int; by_id : bool }
      (** documents, read when they are asked for; there can be so many more of them. With one [by_id] a client is told that it is the last. *)
  | Piped of piped  (** the same through stages that take one document after the other *)
  | Tail of {
      next : pace:(unit -> unit) -> effort:Effort.t -> docs:int -> string list;
      at_end : unit -> bool;
      again : (seconds:float -> (unit -> string list option) -> string list option) option;
    }
      (** the documents of a capped collection or of the log, also those that are still to come: [again] looks when there may be some, as
          {!Engine.await} does, if they are waited for *)
  | Ready of { mutable rest : string list }  (** what had to be computed as a whole, encoded *)
  | Listed of { mutable rest : string list }  (** the same, where the client is told with the last one that it is the last *)
  | Changes of Changes.t

val close : source -> unit
(** For one that no cursor has. Those that have one are closed with it. *)

type cursor = private {
  id : int64;
  ns : string;  (** what the client calls it *)
  owner : string;  (** see {!Session.owner} *)
  session : string option;
  transaction : int64 option;
  snapshot : Snapshots.state option;
  asked : Bson.t;  (** the command that began it *)
  source : source;
  bytes : int;
  since : float;
  no_timeout : bool;
  rest : unit -> unit;  (** what is done when a batch is there and nobody has asked for the next one *)
  mutable left : float;  (** the seconds that it may still take *)
  mutable used : float;
  mutable busy : Running.t option;
}

type t

val found : Engine.cursor -> limit:int option -> Bson.t -> source
(** Of the documents that match this selector. *)

val create : ?most_bytes:int -> ?leaves:(int -> unit) -> unit -> t
(** @param most_bytes that all of them may keep between their batches, 512 MB if it is not said
    @param leaves hears how many bytes one has kept that is gone *)

val add :
  t -> ns:string -> owner:string -> ?session:string -> ?transaction:int64 -> ?snapshot:Snapshots.state -> asked:Bson.t -> ?no_timeout:bool ->
  ?rest:(unit -> unit) -> ?left:float -> source -> int64
(** Its number.
    @raise Query.Refused.Refused (146) if there are too many, or they hold too much *)

val find : t -> owner:string -> int64 -> cursor option

val using : t -> owner:string -> running:Running.t -> int64 -> (cursor -> 'a) -> 'a
(** By one command at a time.
    @raise Query.Refused.Refused if there is none (43), or it is in use (143) *)

val spend : cursor -> float -> unit
(** So many seconds were taken of what it may take. *)

val remove : t -> cursor -> unit

val kill : t -> cursor -> unit
(** Also while it is in use. *)

val count : t -> int
val to_list : t -> cursor list

(** {1 When they end by themselves} *)

val end_sessions : t -> (string -> bool) -> unit
(** The cursors of those sessions. *)

val end_transaction : t -> string -> unit

val expire : t -> known:(string -> bool) -> unused_ms:int -> unit
(** Those that nobody has used for so long, unless they were asked for without that; and those of sessions that are not
    [known] any more. *)

val bson : t -> Bson.t
(** How many there are and were, as [serverStatus] tells it. *)
