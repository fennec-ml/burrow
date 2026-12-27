(** What runs everywhere, in a browser too: MongoDB's values, its queries, and a collection in memory. Programs begin with [open Burrow_core].

    {1 Documents} *)

module Bson = Bson
module Decimal = Decimal
module Ejson = Ejson
module Shell = Shell
module Json = Json
module Codec = Codec
module Limits = Limits
module Base64 = Base64

(** {1 Collections} *)

module Minimongo = Minimongo
module Backend = Backend
module Memory = Memory
module Gridfs = Gridfs
module Url = Url

(** {1 Queries} *)

module Query = Query
module Refused = Query.Refused
(** The same as {!Query.Refused}, for short. *)

(** {1 Under live queries}

    For whoever sends on what changes, or makes another kind of database. *)

module Observer = Observer
module Live = Live
module Routes = Routes
module Hearer = Hearer
module Fanout = Fanout
module Writes = Writes
module Once = Once
