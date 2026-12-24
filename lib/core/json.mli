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

val parse_opt : string -> t option

val to_string : t -> string
(** JSON has no NaN and no infinity: they become [null]. *)

val int_cutoff : float
(** Whole numbers below it are written without a fraction or an exponent. *)

val member : string -> t -> t option
val to_string_opt : t -> string option
val to_list_opt : t -> t list option
