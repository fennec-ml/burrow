(** What a change stream says of an entry in the log.

    {[
      let options = { Change_event.usual with full = Looked_up } in
      Change_event.of_entry options ~about:Database ~db:"shop" engine entry
      (* [{_id: ..., operationType: "update", clusterTime: ..., wallTime: ..., ns: {db: "shop", coll: "orders"}, documentKey: {_id: 1},
           updateDescription: {...}, fullDocument: {...}}] *)
    ]} *)

type about = Everything | Database | Collection of string

(** Where a whole document comes from. *)
type full =
  | As_logged  (** it is there if the log has it anyhow: of what is new *)
  | Looked_up  (** as it is by now *)
  | If_there  (** as it was then, if its collection keeps that *)
  | Required  (** and if it does not, that is an error *)

type options = {
  full : full;  (** the document after an update *)
  before : full;  (** the one before any change, which is not looked up *)
  expanded : bool;  (** more kinds of events, and more in each *)
  raw : bool;  (** what an update has changed as the log has it *)
  same_collection : bool;  (** looks up nothing in another collection that has the name by now *)
}

val usual : options

(** A document that is required and was not kept. *)
type lack = {
  unknown : string list;  (** the fields that nobody can ask for then *)
  why : string Lazy.t;  (** as MongoDB says it, with the number 47 *)
}

type t = {
  fields : Answer.t;
  ends : bool;  (** the stream, which gets nothing more *)
  lacks : lack option;  (** which is an error unless a stage leaves the event out without looking for it *)
}

val is_of_the_system : string -> bool
(** Of a collection with this name nobody hears. *)

val of_entry : options -> about:about -> db:string -> Burrow.Engine.t -> Burrow.Oplog.entry -> t list
(** @param about what the stream is asked about
    @param db the name of the database that the entry is from *)
