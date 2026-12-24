(** The values of MongoDB. Everything else here is made of them, on a server as in the browser.

    {[
      let ada = Bson.(doc [ ("name", str "ada"); ("scores", array [ int 4; int 5 ]); ("since", time (Unix.gettimeofday ())) ]) in
      Bson.get_string ada "name" = Some "ada"
    ]} *)

type t =
  | Null
  | Bool of bool
  | Int of int
  | Int64 of int64
  | Float of float
  | String of string
  | Document of (string * t) list  (** ordered fields, [name → value] *)
  | Array of t list
  | Object_id of string  (** 24 hexadecimal digits, whose letters are small: see {!oid} *)
  | Date of int64  (** milliseconds since the Unix epoch *)
  | Timestamp of { t : int; i : int }  (** BSON timestamp: seconds [t] + ordinal [i] *)
  | Binary of { subtype : int; data : string }  (** [data] is the bytes themselves *)
  | Regex of { pattern : string; options : string }
  | Decimal128 of string  (** as {!Decimal.to_string} writes it, and MongoDB *)
  | Code of string  (** JavaScript code without scope *)
  | Code_with_scope of string * (string * t) list
  | Symbol of string
  | Min_key
  | Max_key

(** {2 Making them} *)

val doc : (string * t) list -> t
val str : string -> t
val int : int -> t
val int64 : int64 -> t
val float : float -> t
val bool : bool -> t
val array : t list -> t
val null : t

val time : float -> t
(** A [Date] from the seconds since 1970, as [Unix.gettimeofday ()], [Eio.Time.now clock] and [Ptime.to_float_s] have them. *)

val date : int64 -> t
(** The same from milliseconds. *)

val oid : string -> t
(** An ObjectId from its digits. They are not checked, unlike by {!object_id_of_string}. *)

val object_id_of_string : string -> t option
(** [None] unless it is 24 hexadecimal digits. *)

val is_operator_key : string -> bool
(** Whether it begins with [$]. *)

(** {2 Looking into a document}

    Only at its own fields, not along a path with dots. Anything but a document has none. *)

val get : t -> string -> t option
val fields : t -> (string * t) list

(** With the type it should have, and [None] if it has another. *)

val get_string : t -> string -> string option

val get_int : t -> string -> int option
(** Also an [Int64]. *)

val get_float : t -> string -> float option
(** Any number. *)

val get_bool : t -> string -> bool option

val get_time : t -> string -> float option
(** A [Date], in seconds since 1970. *)

val get_list : t -> string -> t list option

val as_float : t -> float option
(** Any of the four kinds of number, as a float. *)

val decimal : t -> Decimal.t
(** Any of the four kinds of number, exactly. Zero for anything else. *)

val is_int32 : int -> bool
(** Whether MongoDB would store this [Int] in 32 bits. A larger one is an int64 there. *)

val payload : subtype:int -> string -> string
(** The bytes of a [Binary] as MongoDB stores and compares them. In subtype 2, which is old, the length of the data comes
    first once more. *)

(** {2 Order} *)

val compare : t -> t -> int
(** MongoDB's order over all values: by type first, then by value. Numbers of every kind compare by value and exactly, and
    NaN comes before them. Documents compare field by field, so the order of fields counts. *)

val prefix : t -> int
(** A number in that order: a value with a smaller one comes first. Only {!compare} can tell values with the same one apart. *)

val equal : t -> t -> bool
(** [equal a b] is [compare a b = 0]: [Int 1] equals [Float 1.0]. *)

val same : t -> t -> bool
(** Whether they are stored alike, so [Int 1] and [Float 1.0] are not the same, and neither are the two zeros. If they are,
    there is nothing to write or to tell. *)

val hash : t -> int
(** Equal values have equal hashes. *)

val field : string -> (string * t) list -> t option
(** The first field of that name. *)

val same_name : string -> string -> bool
(** [String.equal], but sooner done where the first letters differ. *)

val type_rank : t -> int
(** The place of a value's type in that order; the kinds of number share one. *)

(** {2 Showing them} *)

val to_string : t -> string
(** For people: [{a: 1, b: "x"}]. {!Ejson} is the form that can be read again. *)

val float_to_string : float -> string
(** As few digits as read back to the same number. *)

val brief : t -> string
(** The same, without what comes after ten thousand bytes: for a message about a value of any size. *)

val pp : Format.formatter -> t -> unit [@@ocaml.toplevel_printer]
