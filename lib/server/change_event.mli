(** What a change stream says of an entry in the log.

    {[
      Change_event.(of_entry (options (Bson.doc [ ("fullDocument", Bson.str "updateLookup") ])) ~about:Database ~db:"shop" ~find entry)
      (* [{operationType: "update", ns: {db: "shop", coll: "orders"}, documentKey: {_id: 1}, updateDescription: {...}, fullDocument: {...}}] *)
    ]} *)

type about = Everything | Database | Collection of string
type options

val fields : (string * Fields.kind) list
val flag : Bson.t -> string -> bool
val options : Bson.t -> options
(** @raise Query.Refused.Refused *)

type t = { fields : Answer.t;  (** without the [_id] *) ends : bool  (** the stream, which gets nothing more *) }

val of_entry : options -> about:about -> db:string -> find:(string -> Bson.t -> string option) -> Burrow.Oplog.entry -> t list
(** @param about what the stream is asked about
    @param db where the entry is from
    @param find gives the present document of a collection by its [_id], encoded
    @raise Query.Refused.Refused (47) if the options require a document that is not kept *)
