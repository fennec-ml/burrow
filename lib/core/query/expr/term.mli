(** What the operators are written with: terms, their arguments, and the variables they give names to.

    An operator is a function from a {!call}, which is its name and its arguments as they were written, to a {!t}:

    {[
      let half = Term.unary (fun op v -> if Query.Num.is_number v then Query.Num.times v (Float 0.5) else Term.needs 14 op "a number" v)
    ]}

    Everything here is made for reading an expression once and running it often, by several domains at the same time: whatever
    changes while it runs is in its {!env}. *)

(** {2 Values} *)

val missing : Bson.t
(** Stands for the absence of a value. Compare with [==]. *)

val nothing : Bson.t -> bool
(** Null or {!missing}. *)

val or_null : Bson.t -> Bson.t
(** Null for {!missing}. *)

val kind : Bson.t -> string
(** The name of its type, or ["missing"]. *)

val bool : bool -> Bson.t
val str : string -> Bson.t
val int : int -> Bson.t

val sign : int -> Bson.t
(** -1, 0 or 1. *)

val truthy : Bson.t -> bool
(** Everything but false, zero, null and {!missing}. *)

val compare : Bson.t -> Bson.t -> int
(** As {!Bson.compare}, with {!missing} below null. *)

val unsigned : int -> int64
(** Of 32 bits, as a timestamp has them. *)

val instant : Bson.t -> int64 option
(** The milliseconds of what MongoDB takes for a time: a date, a timestamp or an ObjectId. *)

(** {2 Refusals} *)

val needs : int -> string -> string -> Bson.t -> 'a
(** [needs code op what v]: the operator needs something else than [v]. *)

val elements : int -> string -> Bson.t -> Bson.t list
(** Of an array, or refused. *)

val small : int -> string -> string -> Bson.t -> int
(** A number for a place or a size. It is refused with [code] if it is none, and with the next one if it is not whole or has more than
    32 bits. *)

val as_long : Bson.t -> int64
(** Of any number, without its fraction. *)

val room : int
(** The bytes that MongoDB lets the value of an array operator have. *)

val spend : string -> int -> Bson.t -> int
(** [spend op left v]: what of [left] bytes is left for others, or refused (146). A value that is there in several places counts in
    each, so that nothing small in memory can be endless to who goes through it. *)

val check_text : int -> unit
(** The length of a text that is to be made. MongoDB has none of 16 MB (10334). *)

(** {2 Terms} *)

type env = { root : Bson.t; slots : Bson.t array; mutable turns : int }
(** The document, the values that variables have at the moment, and how many turns all loops have made. *)

type t = Constant of Bson.t | Computed of { form : form; run : env -> Bson.t }

(** What it is made of, for who computes it in another way than by [run]: C does that for many documents at once, see {!Formula}. *)
and form =
  | Other  (** nobody but [run] knows *)
  | Always of Bson.t  (** a constant for who wants to be asked for it, see {!late} *)
  | Root  (** the document *)
  | Cell of Bson.t ref  (** what somebody sets before each time that it runs *)
  | Slot of int  (** a variable *)
  | Along of string list * t  (** these names in a value, as a path goes through it *)
  | Operator of string * t list  (** and all that it depends on, in the order of its arguments *)
  | Named of string * (string * t) list  (** the same for one whose arguments have names *)
  | Object of (string * t) list
  | Elements of t list  (** of an array, in which null stands for what is missing *)
  | Let of (int * t) list * t  (** all of these variables are given a value first *)
  | Loop of string * int * t list
      (** [$map] over an array, with a body; [$filter] with a test, and how many there may be; [$reduce] with a body, and what it begins with. The
          element is in this slot, its place in the next one; for a [$reduce] the value is in that, and the place behind it. *)
  | Between of t * Bson.t array * Bson.t option
      (** Which two of these bounds, which rise, a value is between: it is the lower one, or can be the same. What is given behind them is for a value that is
          between none, and without that such a one is refused. *)

type frame = { mutable size : int; mutable failed : exn option; mutable used : t list }
(** What is found out about an expression while it is read: how many slots it needs, the first constant part that MongoDB refuses, and
    the variables that occur. *)

type scope = { vars : Vars.t; locals : (string * t) list; depth : int; late : bool; frame : frame; build : scope -> Bson.t -> t }
type call = { op : string; arg : Bson.t; scope : scope }

val opaque : (env -> Bson.t) -> t
(** One of which nobody knows more than how to run it. *)

val value : env -> t -> Bson.t
val is_constant : t -> bool

val joined : int -> string -> env -> t list -> Bson.t list
(** The {!elements} of several arrays, one after the other. Raises [Exit] if one of them is {!nothing}. *)

val nowhere : unit -> env
(** No document at all, for what is constant. *)

val turn : env -> unit
(** To be called for each turn of a loop that computes an expression; see {!Pace}. *)

(** {2 Constants}

    MongoDB computes most of what is constant before it looks at a document, and refuses the whole query if that fails: also where the
    value would never be needed. *)

val combine : ?form:form -> call -> t list -> (env -> Bson.t) -> t
(** What is computed from these terms; a constant if they are. Its form is an [Operator] with them, unless it is told. *)

val combine_parts : call -> (string * t) list -> (env -> Bson.t) -> t
(** The same with names. *)

val map : ?form:form -> call -> (Bson.t -> Bson.t) -> t -> t

val in_turn : t -> t
(** The same, which is a {!turn}. *)

val many : t list -> t list
(** Each {!in_turn} if they are more than a few. *)

val prepared : t list -> (env -> 'a) -> env -> 'a
(** Something other than a value, worked out once if it needs no more than constants. *)

val once : call -> t list -> (env -> 'a) -> env -> 'a
(** {!prepared}, and refused as early as a constant. *)

val late : call -> call
(** For the operators that leave the constants among their arguments alone until they are asked for. *)

val at_once : call -> call
(** For an argument that has to be a constant, wherever the expression stands. *)

(** {2 Paths} *)

val field : string -> (string * Bson.t) list -> Bson.t
(** The first with this name, or {!missing}. *)

val along : string list -> t -> t
(** What is at these names in a value. Where there is an array on the way it is one of what each document in it has there. *)

(** {2 Parts that may be dropped} *)

type part = private { term : t; failed : exn option; used : t list }

val apart : call -> (Bson.t -> t) -> Bson.t -> part
(** Reads something that a constant may make superfluous. *)

val keep : call -> part -> t

val keep_error : call -> part -> unit
(** Drops it, but not what is refused in it. *)

(** {2 Arguments} *)

val build : call -> Bson.t -> t
val arguments : call -> Bson.t list

val all : call -> t list
(** [{$op: a}] is short for [{$op: [a]}]. *)

val exactly : call -> int -> 'a list -> 'b
(** Refuses these: the operator takes so many. *)

val one : call -> t
val two : call -> t * t
val three : call -> t * t * t
val between : int -> int -> call -> t list

val unary : (string -> Bson.t -> Bson.t) -> call -> t
(** From a function of the operator's name and its one argument. *)

val unary_or_null : (string -> Bson.t -> Bson.t) -> call -> t
(** Null for {!nothing}. *)

val binary : (string -> Bson.t -> Bson.t -> Bson.t) -> call -> t
val binary_or_null : (string -> Bson.t -> Bson.t -> Bson.t) -> call -> t

val collation : call -> Collation.t option

val seen : call -> t -> t
(** What the collation sees of it, for who compares it and does not give it away. *)

val compared : (string -> Bson.t -> Bson.t -> Bson.t) -> call -> t
(** {!binary} of what is {!seen} of both. *)

(** What MongoDB makes of many arguments beforehand, which the last digit of a sum shows, or the type of the smallest number. It
    computes some of the constants: those at the beginning, each run of them, or all, which then come last. The last two also take
    the arguments of the same operator among theirs for their own: [{$sum: [a, {$sum: [b, c]}]}] is [{$sum: [a, b, c]}]. *)
type order = As_written | From_the_left | In_order | In_any_order

val nary : order -> (string -> env -> t list -> Bson.t) -> call -> t

(** {2 Arguments with names} *)

val named : ?needed:(int * string) list -> call -> not_object:int -> unknown:int -> string list -> (string * t) list
(** The parts of [{$op: {input: …, as: …}}], which are refused with [unknown] if they have another name than these. Those that are
    [needed] are looked for before any is read, and refused with their number if they are not there; then all are read in the order of
    the names. Of a part that is written twice the last one counts. *)

val unread : ?needed:(int * string) list -> call -> not_object:int -> unknown:int -> string list -> (string * Bson.t) list
(** The same as they were written. *)

val named_by :
  ?needed:(int * string) list -> (string -> Bson.t -> 'a) -> call -> not_object:int -> unknown:int -> string list -> (string * 'a) list

val last_ones : (string * 'a) list -> (string * 'a) list
(** Without those that come again later. *)

val part : string -> (string * 'a) list -> 'a option

val get : string -> (string * 'a) list -> 'a
(** One that was [needed]. *)

val need : call -> int -> string -> (string * 'a) list -> 'a
(** One that is looked for after all have been read, and refused with that number if it is not there. *)

val part_or : Bson.t -> string -> (string * t) list -> t

(** {2 Variables} *)

val check_name : ?own:bool -> string -> unit
(** Whether somebody may call a variable so. MongoDB's [own] ones begin with a capital; of them only [CURRENT] can be given
    another value, which is where [$field] then begins. *)

type variable

val bind : scope -> string -> scope * variable
val assign : env -> variable -> Bson.t -> unit
val current : env -> variable -> Bson.t

val slot : variable -> int

val is_used : call -> variable -> bool
(** Once what may use it has been read. *)

(** {2 Searching} *)

val bounds : call -> wrong:int -> negative:int -> env -> t list -> int * int
(** Where a search in a string or an array begins and ends, if that is told. *)
