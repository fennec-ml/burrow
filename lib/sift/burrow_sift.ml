(** Typed documents: a record type says what is in a collection, and the compiler reads every query. Programs that use it begin with
    [open Burrow_sift] beside [open Burrow_core].

    {1 What a value is} *)

module Sift = Sift

(** {1 Queries over the fields of a type} *)

module Filter = Filter
module Update = Update
module Sort = Sort
module Projection = Projection

(** {1 A type and its collection} *)

module Collection = Collection
module Index = Index
module Schema = Schema
module Typed = Typed
