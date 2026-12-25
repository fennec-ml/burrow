(** How documents go through a pipeline. A stage is handed one document after the other and hands on what becomes of it, so
    that nothing is held but what a stage must remember.

    {[
      let doubled = Flow.map (fun doc -> Bson.doc [ ("twice", Bson.array [ doc; doc ]) ]) in
      Flow.run (Flow.compose [ Flow.skip 10; doubled; Flow.limit 5 ]) (List.to_seq docs)
    ]} *)

type sink = {
  push : Bson.t -> bool;  (** Takes a document, and says whether it wants more. If it does not, it must not get another. *)
  finish : unit -> unit;  (** Comes once, after the last document. *)
}
(** @canonical Burrow_core.Query.Output.writing *)

type stage = sink -> sink
(** From what takes the documents after it to what takes those before it. What a stage remembers is made here, for one run. *)

val run : ?most:int -> stage -> Bson.t Seq.t -> Bson.t list
(** Reads no further than the stage wants.
    @raise Refused.Refused for more than [most] documents in the end *)

val feed : Bson.t Seq.t -> sink -> unit
(** The documents, or as many of them as are wanted, and the end. *)

val all : (sink -> unit) -> Bson.t list
(** What something gives to who takes everything. *)

val some : most:int -> (sink -> unit) -> Bson.t list option
(** The same, or [None] if it is more than that, or takes more than the 100 MB that may be kept only to save time. *)

val compose : stage list -> stage
val map : (Bson.t -> Bson.t) -> stage
val filter : (Bson.t -> bool) -> stage
val filter_map : (Bson.t -> Bson.t option) -> stage
val skip : int -> stage

val limit : int -> stage
(** At least 1. *)

val runs : (Bson.t -> Bson.t -> bool) -> (Bson.t list -> Bson.t list) -> stage
(** Holds documents as long as the next one is the same as the last, and gives what becomes of them together. *)

type gathering = { add : Bson.t -> unit; result : unit -> Bson.t Seq.t }

val gather : (unit -> gathering) -> stage
(** What has nothing to give before it has seen everything. *)

val batches : ?known:(Bson.t -> Bson.t option) -> size:(unit -> int) -> (Bson.t list -> Bson.t list) -> stage
(** For what is cheaper for many at once. Before each batch it is asked how many documents are to be in it. What becomes of a document can be [known]: then it waits
    for no others, unless some wait already. If they are large, fewer are in it. *)

val together : ?known:(Bson.t -> Bson.t option) -> most:int -> (Held.t -> Bson.t list -> Bson.t list) -> stage
(** The same for what looks for something with one request for all of them, from a hundred at first up to so many. It counts what it finds for them, all of
    which is held until each has got its own. If that is too much it is asked again for a half of them, and then for the other one, and if it was much the
    next batch is a smaller one. *)
