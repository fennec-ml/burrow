(** Fingerprints of what a database holds, as [dbHash] gives them: two that are the same hold the same documents, whether they are
    here or in a mongod.

    {[
      Fingerprint.run ask (* { collections: { orders: "b64968d4fb5cb9d0b3110bd44c65d0d7" }, md5: "ac93…", … } *)
    ]} *)

val run : Ask.t -> Answer.t
