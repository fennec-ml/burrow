(** Documents that came from elsewhere, encoded. Most of them can be kept byte by byte, and nobody has to read them.

    {[
      match Sent.arranged document with
      | "" -> Engine.insert db people (Codec.decode document)
      | bytes -> (* these are what a collection keeps *)
    ]}

    That is so if {!Burrow_core.Codec.encode} would write the same for what {!Burrow_core.Codec.decode} reads. Whatever the bytes are, none beyond them is read. *)

external end_of : string -> int -> int = "burrow_sent_end_of" [@@noalloc]
(** Where the document ends that begins there, if it is such a one. 0 if it is another one or none, which {!Burrow_core.Codec} has to say. *)

external arranged : string -> string = "burrow_sent_arranged"
(** The document as a collection keeps it, with the [_id] in front, which is the same string if it is there. Empty if it has no [_id] or two, if it has an empty
    timestamp, which stands for the time, or if it is not such a one. *)
