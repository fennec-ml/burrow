(** Plain JSON, for {!Ejson}. Small, and the same in the browser.

    {[
      match Json.member "stock" (Json.parse {|{"item": "shoe", "stock": 4}|}) with
      | Some (Number n) -> n
      | _ -> 0.
    ]} *)

type t = Null | Bool of bool | Number of float | String of string | List of t list | Obj of (string * t) list

exception Parse_error of string

val parse : ?number:(string -> t) -> ?half:(unit -> int) -> string -> t
(** [number] makes of a number's text something else than a {!Number}, and [half] of half a surrogate pair something else than
    U+FFFD.
    @raise Parse_error also if it is nested too deeply. *)

type 'a makers = {
  null : 'a;
  bool : bool -> 'a;
  number : string -> 'a;  (** from its text *)
  string : string -> 'a;
  list : 'a list -> 'a;
  obj : (string * 'a) list -> 'a;
}

val read : ?half:(unit -> int) -> 'a makers -> string -> 'a
(** What {!parse} does, for whoever wants something else than a {!t}: these make it, without a [t] in between. *)

val parse_opt : string -> t option

val to_string : t -> string
(** JSON has no NaN and no infinity: they become [null]. *)

val write : Buffer.t -> t -> unit

val write_text : Buffer.t -> string -> unit
(** With its quotes. It becomes UTF-8 in any case: for bytes that are no letter stands U+FFFD. *)

val write_int : Buffer.t -> int -> unit

val number_to_string : float -> string
(** As short as it can be and still be the same number. *)

val int_cutoff : float
(** Whole numbers below it are written without a fraction or an exponent. *)

val bson_of_number : float -> Bson.t
(** JSON does not say which kind of number one is: a whole one below that is an [Int], or an [Int64] where an [int] has no room for it, as in JavaScript. *)

val member : string -> t -> t option
val to_string_opt : t -> string option
val to_list_opt : t -> t list option
