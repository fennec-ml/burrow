(** Documents as [mongosh] and MongoDB's manual write them, so that a query can be pasted from there.

    {[
      let few = Shell.doc "{ status: 'A', qty: { $lt: 30 }, item: /^p/ }"
      let since_december = Shell.doc "{ _id: ObjectId('507f1f77bcf86cd799439011'), at: { $gte: ISODate('2026-12-01') } }"
      let sold = Shell.docs "[ { $match: { paid: true } }, { $group: { _id: '$item', sold: { $sum: '$count' } } } ]"
    ]}

    Names need no quotes, texts have either kind, and a comment or a comma after the last one does no harm. It knows [ObjectId], [ISODate], [new Date],
    [UUID], [BinData], [Timestamp], [NumberInt], [NumberLong], [NumberDecimal], [MinKey], [MaxKey] and regular expressions between slashes. A number is what the
    shell makes of it: [5] and [5.0] are an int. What {!Ejson} reads is read here too.

    This is for what a program has in its own source. What comes from outside never goes into such a text, but beside it as a value:
    [Bson.(doc [ ("name", str typed_in) ])]. A text that is needed often is best read once, at the top of the file.

    @raise Json.Parse_error where it cannot be read, with the line and the column *)

val doc : string -> Bson.t

val docs : string -> Bson.t list
(** An array of documents, such as a pipeline, or a single one. *)

val pp : Format.formatter -> Bson.t -> unit [@@ocaml.toplevel_printer]
(** The other way, as {!Bson.to_string}: for the toplevel, and for [%a]. *)
