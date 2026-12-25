(** The measurements of a time series for whoever calculates with them. Their buckets have a column for each field, which is one already where a calculation needs it:
    nobody makes documents of them, but for somebody who asks for these. *)

type t = {
  control : string;
  count : string;  (** in the document of a bucket the field with this name, in the one named [control], says how many measurements it has *)
  columns : string;  (** and this one has their columns, see {!Columns} *)
  common : (string * string) option;  (** a field that all of them have in common, and its name in them *)
  maybe : Query.Selector.test option;  (** which buckets can have one that counts: the others are not opened *)
  surely : Query.Selector.test option;  (** and all measurements of these count, whatever the calculation asks *)
  only : string list option;  (** a document of one of them has only the fields with these names, if somebody asks for it *)
}

val make :
  control:string -> count:string -> columns:string -> ?common:string * string -> ?maybe:Query.Selector.test -> ?surely:Query.Selector.test ->
  ?only:string list -> unit -> t
(** @param only paths, and it is about what these begin with *)
