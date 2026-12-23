(** MongoDB's documents on the disk of this process.

    Most programs open a database with {!Burrow_db} and an address. This is the engine behind [burrow://]: what it can do beyond
    what every database can is here, like backups, replicas and what a query costs. *)

include module type of struct include Burrow_core end

module Check = Check
module Bell = Bell
module Bucket_query = Bucket_query
module Clock = Clock
module Engine = Engine
module Databases = Databases
module Effort = Effort
module Elsewhere = Elsewhere
module Gathered = Gathered
module Kind = Kind
module Oplog = Oplog
module Replica = Replica
module Sent = Sent
module Store = Store
module Turns = Turns
module Validation = Validation
