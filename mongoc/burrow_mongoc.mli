(** [mongodb://] addresses for {!Burrow_db}, through MongoDB's own C driver, which is built in.

    {[
      let () = Burrow_mongoc.install ()
      (* and from here on *)
      let db = Burrow_db.connect ~sw "mongodb+srv://shop:secret@cluster0.example.net/shop?retryWrites=true&w=majority"
    ]}

    {1 What an address can say}

    It has the options of MongoDB's drivers, so it works as whoever runs the servers gives it out. What there is to know of them here:

    - [maxPoolSize], 100 by default, is how many commands are under way at the same time. The others wait for their turn, or for
      [waitQueueTimeoutMS] if that is said. Live queries have one more connection for each database, which does not count.
    - [retryWrites] and [retryReads] are on. When a connection breaks, or another server becomes the primary, reads and writes to one
      document each are sent again until [serverSelectionTimeoutMS] is over, which is 30 seconds. A server that hangs is given up after
      [heartbeatFrequencyMS] and [connectTimeoutMS], 10 seconds each.
    - [socketTimeoutMS] is better left out: a command may take as long as it takes, while its server lives.
    - [readPreference], with its tags and [maxStalenessSeconds], and [readConcernLevel] are for queries outside a transaction. [w], [journal]
      and [wTimeoutMS] are for writes and commits.
    - [authMechanism] can be [SCRAM-SHA-256], [SCRAM-SHA-1], [PLAIN], [MONGODB-X509], [MONGODB-AWS], or [MONGODB-OIDC] with the [ENVIRONMENT]
      [azure], [gcp] or [k8s]. There is no Kerberos.
    - [compressors=zlib] is built in, [snappy] and [zstd] are not: the server and the driver use what both have, or nothing.
    - [minPoolSize], [maxIdleTimeMS] and [maxConnecting] change nothing. A connection is opened when there is something to do, and tried after
      a rest before anything relies on it. *)

val install : unit -> unit

module Client = Client
module Mongod = Mongod
