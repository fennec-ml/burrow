(** What a change stream says of an entry in the log.

    {[
      let options = { Change_event.usual with full = Looked_up } in
      Change_event.of_entry options ~about:Database ~db:"shop" ~id ~find entry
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

type t = { fields : Answer.t; ends : bool  (** the stream, which gets nothing more *) }

val is_of_the_system : string -> bool
(** Of a collection with this name nobody hears. *)

val of_entry :
  options -> about:about -> db:string -> id:(ends:bool -> Bson.t) -> find:(Burrow.Oplog.entry -> string option) -> Burrow.Oplog.entry -> t list
(** @param about what the stream is asked about
    @param db where the entry is from
    @param id gives the token of the event
    @param find looks up the document that the entry is about, encoded
    @raise Query.Refused.Refused (47) if the options require a document that is not kept *)
