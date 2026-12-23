(** [filemd5]: the MD5 of a file that lies in GridFS, by which drivers of former times saw that they had written it well.

    {[
      (* { filemd5: ObjectId("6754ed8e584bc9ceaae3c072"), root: "fs" } *)
      File_hash.run ask (* { numChunks: 2, md5: "5eb63bbbe01eeed093cb22bb8f5acdc3" } *)
    ]} *)

val chunks : Ask.t -> string
(** The collection that has the parts of the file. *)

val run : Ask.t -> Answer.t
