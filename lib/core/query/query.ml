(** MongoDB's queries, asked of any documents, wherever they come from. *)

module Matcher = Matcher
module Modifier = Modifier
module Projection = Projection
module Sorter = Sorter
module Aggregate = Aggregate
module Distinct = Distinct
module Id = Id
module Diff = Diff
module Delta = Delta
module Collation = Collation
module Refused = Refused

(** {1 What they are made of} *)

module Vocabulary = Vocabulary
module Expr = Expr
module Vars = Vars
module Path = Path
module Pattern = Pattern
module Calendar = Calendar
module Best = Best
module Pace = Pace
module Script = Script

(** {1 For a store with indexes} *)

module Key = Key
module Key_codec = Key_codec
module Selector = Selector
module Bounds = Bounds
module Plan = Plan
module Grouping = Grouping
module Output = Output
module Text_index = Text_index
module Text_way = Text_way
module Scored = Scored
module Scoring = Scoring
module Wildcard = Wildcard

(** {1 Places} *)

module Geo = Geo
module Geojson = Geojson
module Shape = Shape
module Area = Area
module Ring = Ring
module Cell = Cell
module Globe = Globe
module Cube = Cube
module Flaw = Flaw

(**/**)

(* What the database on disk needs, and nobody else meets. The documentation does not show it. *)

module Schema = Schema
module Declared = Declared
module Named = Named
module Json_schema = Json_schema
module Message = Message
module Key_pattern = Key_pattern
module Columnstore = Columnstore
module Invalid = Invalid
module Date_text = Date_text
module Num = Num
module Total = Total
module Fold = Fold
module Formula = Formula
module Calculation = Calculation
module Element_order = Element_order
module Facts = Facts
module Placed = Placed
module Covered = Covered
module Nearby = Nearby
module Fusion = Fusion
module Overlap = Overlap
module Side = Side
module Leaf = Leaf
module Cover = Cover
module Chance = Chance
module Smoothing = Smoothing
