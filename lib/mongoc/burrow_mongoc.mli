(** What is behind the [mongodb://] addresses of {!Burrow_db}: MongoDB's own C driver, which is built in. A program needs nothing from here to use one.

    {[
      let db = Burrow_db.connect ~sw "mongodb+srv://shop:secret@cluster0.example.net/shop?retryWrites=true&w=majority"
    ]}

    {1 What an address can say}

    It has the options of MongoDB's drivers, so it works as whoever runs the servers gives it out. What there is to know of them here:

    - [directConnection=true] stays with the server of the address. Without it the driver goes to all members of its replica set, by the names
      that the set has for them, and those of a set in a container are often not known outside of it.
    - [tls=true] encrypts, and [tlsCAFile] is for a certificate that the system does not know. The server has to be called as its certificate
      says, and a Burrow by a name: it does not take an address in numbers.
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

module Client = Client
module Mongod = Mongod

(**/**)

(* for Burrow_db *)
module Driver = Driver
