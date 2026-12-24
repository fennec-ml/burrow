(** Functions in JavaScript, as [$where] and [$function] have them.

    What runs them is a library of its own, [burrow.javascript], so that a program without it does not carry one:

    {[
      let () = Burrow_javascript.install () in
      let vars = { Query.Vars.none with scripts = Some (Query.Script.make ()); conditions = true } in
      Query.Matcher.(matches (compile ~vars (Bson.doc [ ("$where", Bson.str "this.price * this.count > 100") ])) doc)
    ]} *)

type condition = {
  holds : Bson.t -> bool;
  holds_at : at:int -> size:int -> bool;  (** of a document in BSON at this address, which has to stay good until the answer is there *)
}
(** @canonical Burrow_core.Query.Script.condition *)

(** What the library gives: its functions share their variables, and what they do to the objects that JavaScript brings along. *)
type machine = {
  condition : string -> condition;  (** @raise Refused.Refused (139) for what is no JavaScript *)
  func : string -> kept:bool -> Bson.t list -> Bson.t;  (** see {!val-func} *)
  fold : string -> kept:bool -> Bson.t -> Bson.t list -> Bson.t;  (** see {!val-fold} *)
  emitting : string -> Bson.t -> Bson.t list;  (** see {!val-emitting} *)
  rest : unit -> unit;  (** see {!val-rest} *)
}

type shared
(** What several operations share, as all statements of an update do: the variables of their conditions, and by themselves those of their other functions.
    @canonical Burrow_core.Query.Script.shared *)

val share : ?beside:shared -> unit -> shared
(** @param beside
      what other statements of the command share, which are about another database: the conditions here know another [system.js], and have variables of their
      own, but all other functions have the same ones *)

val rest : shared -> unit
(** Gives back all memory. A function that is called again begins anew, and finds no variable that another one has left. *)

type t
(** The functions of one operation.
    @canonical Burrow_core.Query.Script.t *)

val make : ?shared:shared -> ?stored:(unit -> Bson.t list) -> ?scope:(unit -> (string * Bson.t) list option) -> unit -> t
(** There is no machine before the first function needs one.
    @param stored the documents of [system.js], which conditions know, and all functions where there is a [scope]
    @param scope the variables that a [mapReduce] gives its functions *)

val of_ : t option -> t
(** Those of {!Vars.t}, where they are needed.
    @raise Refused.Refused (4660800) where there can be none *)

val condition : t -> Bson.t -> condition
(** What a [$where] says.
    @raise Refused.Refused if that is no function, and (6108304) without a library for them *)

val func : t -> string -> kept:bool -> Bson.t list -> Bson.t
(** With all its arguments. The text is looked at when it is called for the first time.
    @param kept whether what comes back only goes to another function, which finds there again what was [undefined]. For all others that is null
    @raise Refused.Refused
      (31264) without a library for them, and with what goes wrong in the function, or with what its text has that is no JavaScript *)

val fold : t -> string -> kept:bool -> Bson.t -> Bson.t list -> Bson.t
(** Calls it once for each of these arrays of arguments, with what the last call gave before them, and first of all with this. *)

val emitting : t -> string -> Bson.t -> Bson.t list
(** The [map] of a [mapReduce], which is called on this document: what it emits, as documents [{k, v}], whose values are kept for another function. *)

val library : (scope:(string * Bson.t) list -> stored:Bson.t list -> machine) option ref
(** What [Burrow_javascript.install] puts here. The functions know these variables, and those that the documents of [system.js] make.
    @raise Refused.Refused if one of these is not as it has to be: 4546000, 10209, 10210 *)
