(** An index on [{"$**": 1}], which has every path of a document: which ones these are, and what lies where.

    {[
      let paths = Query.Wildcard.make "$**" [] in
      let doc = Bson.doc [ ("_id", Int 1); ("a", Bson.doc [ ("b", Int 5); ("c", Array [ Int 7; Bson.doc [ ("d", Int 8) ] ]) ]) ] in
      Query.Wildcard.values paths doc
      (* a.b: 5, a.c: 7, a.c.d: 8; and at a.c there is an array *)
    ]}

    An entry has a path and the value there. What is in an object is there by its own path, and the object itself only if it is empty. An array is
    there by its elements, all at the path of the array, and an array in an array is one value. A name with a dot in it is not there: no path
    leads to it. The [_id] is only there if it is asked for. *)

type t
(** @canonical Burrow_core.Query.Wildcard.t *)

(** {2 Which paths it stands for} *)

val split : string -> string list * bool
(** The names of a path, and whether [$**] is behind them, which is not among them. *)

val projection : string
(** The option that says which: [wildcardProjection]. *)

val check : (string * Bson.t) list -> (string * Bson.t) list -> (string * Bson.t) list
(** Of the keys of an index and what was said of it, that option, if there is one.
    @raise Refused.Refused if it is wrong, or the index is none of these *)

val check_projection : Bson.t -> unit
(** The option alone, whatever index it is for.
    @raise Refused.Refused if it names nothing, or is no projection *)

val make : string -> (string * Bson.t) list -> t
(** By the name of the field, [$**] or [a.b.$**], and the options that {!check} has let through. *)

val chosen : Bson.t -> (string list * bool) list
(** What a projection says, the same for all that mean the same. The [_id] does not stay unless it is asked for. *)

val has : t -> string -> bool
(** Whether values at this path are in the index. *)

val has_all_below : t -> string -> bool
(** And all that is in an object there. *)

val tops : t -> string list option
(** The fields of a document that it looks at, unless it can be any. *)

(** {2 What it has of a document} *)

val array : int
(** There is an array at a path. This and the next two are bits of one number, for {!note} and {!val-place}. *)

val nested : int
(** And an array in it. *)

val long : int
(** A key was too long there, and has lost its end. *)

val note : string -> int -> (string * int) list -> (string * int) list
(** One more of these bits for a path, among those that are known of others. *)

val values : t -> Bson.t -> (string * Bson.t) list * (string * int) list
(** The paths with their values, in no order and perhaps some of them twice, and what is to be noted of paths. {!Path.empty} is that of an empty array.
    If the index has a path then whatever a document has there gives an entry with this path, or with one that goes on behind it. *)

val differing : Bson.t -> Bson.t -> (string * Bson.t) list * (string * Bson.t) list
(** The fields of a document before and after a change that tell all that has changed. What {!values} has of all others is the same in both, and
    comes from no other field. *)

(** {2 Where to look for a path} *)

type place = {
  at : string list;  (** the paths under which its values can be, sorted: [a.0.b] is [a.b] if [a] is an array, and else itself, or either *)
  arrays : int;  (** as {!Path.arrays} *)
  cut : bool;  (** some keys there have lost their end *)
}

val place : t -> string -> known:(string -> int) -> place option
(** [None] if the index does not have this path, or cannot tell what is there, as with [a.0] if [a] has an array in an array, and as with a mongod for two
    numbers one after the other and for a path that ends with an empty name. [known] is what was noted of a path, 0 for nothing. *)

val is_found : Bson.t -> bool
(** Whether all documents that have this value at a path are found there. A null is also what is not there, and of an object or an array there is only
    what is in it. *)

val asked : Selector.node -> string list
(** All paths of which something is asked that an index could know. *)
