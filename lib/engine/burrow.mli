(** MongoDB's documents on the disk of this process.

    Most programs open a database with {!Burrow_db} and an address. This is the engine behind [burrow://]: what it can do beyond
    what every database can is here, like backups, replicas and what a query costs. All of {!Burrow_core} is in here too, so that [open Burrow] is enough. *)

(**/**)

include module type of struct include Burrow_core end

(**/**)

(** {1 The database} *)

module Engine = Engine
module Databases = Databases
module Kind = Kind
module Validation = Validation
module Store = Store

(** {1 Its log, and copies} *)

module Oplog = Oplog
module Replica = Replica
module Check = Check

(** {1 What it costs, and whose turn it is} *)

module Effort = Effort
module Elsewhere = Elsewhere
module Helpers = Helpers
module Turns = Turns
module Bell = Bell
module Clock = Clock

(** {1 For a protocol in front of it}

    {!Burrow_server} hands out documents with these as they lie on the disk. *)

module Bucket_query = Bucket_query
module Gathered = Gathered
module Sent = Sent
