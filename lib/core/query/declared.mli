(** What a command or a stage may say: which fields it has, of which kind each has to be, and what they hold.

    {[
      let count = Query.Declared.(make [ ("query", Object); ("limit", Number); ("skip", Count) ]) in
      Query.Declared.check count "count" cmd;
      Query.Declared.number cmd "limit"
    ]}

    A field that is not known is refused, not passed over: whoever sends it expects something of it. One that is null is as
    good as absent. *)

type kind =
  | Any
  | Text
  | One_of of string list  (** a text that is one of these *)
  | Flag
  | Truth  (** a flag, or a number instead *)
  | Number  (** of any kind; what stands behind the point is cut off *)
  | Count  (** a number that is not negative *)
  | Long  (** a 64-bit integer and nothing else *)
  | Bytes
  | Time  (** a timestamp, as those of the log *)
  | Id  (** an ObjectId *)
  | Uuid  (** 16 bytes, said to be one *)
  | Object
  | List
  | Part of t  (** an object with fields of its own *)
  | Each of kind  (** a list of such *)
  | Not_null of kind  (** where null is refused *)

and t

val make : ?needed:string list -> ?others:bool -> (string * kind) list -> t
(** @param needed these have to be there
    @param others fields that are not in the list are allowed *)

val not_null : (string * kind) list -> (string * kind) list

val check : t -> string -> Bson.t -> unit
(** A command by its name. The first field is what it is asked of, and is looked at if it is in the list.
    @raise Query.Refused.Refused *)

val check_all : t -> string -> Bson.t -> unit
(** The same with the first one, for an object inside of a command. *)

val wrong : string -> Bson.t -> string -> 'a
val missing : string -> string -> 'a

(** {1 Reading}

    Absent is what is not there, and after {!check} there is nothing of another kind. *)

val there : Bson.t -> string -> bool

val object_ : Bson.t -> string -> Bson.t
(** Empty if absent. *)

val object_opt : Bson.t -> string -> Bson.t option
val list : Bson.t -> string -> Bson.t list
val text : Bson.t -> string -> string option
val number : Bson.t -> string -> int option
val long : Bson.t -> string -> int64 option
val flag : ?default:bool -> Bson.t -> string -> bool

val is_number : Bson.t -> bool

val whole : Bson.t -> int option
(** Cut to a whole number, and to one that an [int] can hold. *)

val exact : string -> Bson.t -> int option
(** For the field of this name, where a number has to be a whole one.
    @raise Query.Refused.Refused if it is another; if it is no number at all there is [None] *)
