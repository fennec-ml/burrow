(** Documents that are alike, field by field: all values of one field side by side, each as the difference to the one before it. So a
    measurement takes a few bytes, and it is quick to read one field of many.

    {[
      let columns = Columns.append "" ~rows:0 (List.map Codec.encode measurements) in
      Columns.append columns ~rows:(List.length measurements) [ Codec.encode next ]
    ]} *)

val append : string -> rows:int -> string list -> string
(** The columns of so many documents, and these behind them. *)

type packed = {
  rows : int;  (** so many documents *)
  columns : string;  (** the field with their columns *)
  common : (string * string) option;  (** a field that they have in common, and its name in them. It comes behind the first one of the columns. *)
}

type area
(** Where they lie when they are documents again. *)

val area : unit -> area
val close : area -> unit

val documents : area -> Raw.t -> packed -> ?only:string list -> Query.Selector.test option -> Raw.t list
(** Those that are packed in this document and pass the test, with only the fields that these paths begin with, or with all if these are very
    many. They are gone when the next are read into the same area, or it is closed. *)

val names : string list option -> string list option
(** What these paths begin with: only these columns have to be read. All of them, if they are very many. *)

val rows : ?only:string list -> string -> rows:int -> string
(** All that are packed in these columns, with these of their fields, as an array of BSON: what {!Burrow_core.Codec.decode} takes for a document whose fields have
    no names. *)
