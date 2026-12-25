(* What a value is, as a value itself. Everything else in here goes along it: reading, writing, checking, comparing. *)

type error = { path : string list; msg : string; code : string; params : (string * string) list }

let err ?(code = "") ?(params = []) path msg = { path; msg; code; params }
let at name e = { e with path = name :: e.path }

let error_to_string e = match e.path with [] -> e.msg | path -> String.concat "." path ^ ": " ^ e.msg
let errors_to_string errors = String.concat "; " (List.map error_to_string errors)

exception Invalid of error list

let () = Printexc.register_printer (function Invalid errors -> Some ("a value that its type does not allow: " ^ errors_to_string errors) | _ -> None)

(* what of a check can be said to somebody else: to a database, to a form *)
type hint =
  | H_none
  | H_min_len of int
  | H_max_len of int
  | H_pattern of string
  | H_enum of string list
  | H_min of float
  | H_max of float
  | H_multiple_of of float
  | H_min_items of int
  | H_max_items of int
  | H_unique_items

let code_of_hint = function
  | H_none -> "check"
  | H_min_len _ -> "min_len"
  | H_max_len _ -> "max_len"
  | H_pattern _ -> "pattern"
  | H_enum _ -> "one_of"
  | H_min _ -> "min"
  | H_max _ -> "max"
  | H_multiple_of _ -> "multiple_of"
  | H_min_items _ -> "min_items"
  | H_max_items _ -> "max_items"
  | H_unique_items -> "unique_items"

let params_of_hint = function
  | H_min_len n | H_max_len n | H_min_items n | H_max_items n -> [ ("n", string_of_int n) ]
  | H_pattern p -> [ ("pattern", p) ]
  | H_enum names -> [ ("values", String.concat ", " names) ]
  | H_min f | H_max f | H_multiple_of f -> [ ("n", Json.number_to_string f) ]
  | H_none | H_unique_items -> []

type _ shape =
  | TString : string shape
  | TInt : int shape
  | TFloat : { allow_nonfinite : bool } -> float shape
  | TBool : bool shape
  | TDate : int64 shape
  | TId : string shape
  | TBson : Bson.t shape
  | TUnit : unit shape
  | TList : 'a shape -> 'a list shape
  | TOption : 'a shape -> 'a option shape
  | TMap : 'a shape -> (string * 'a) list shape
  | TCheck : ('a -> bool) * string * hint * 'a shape -> 'a shape
  | TNorm : ('a -> 'a) * 'a shape -> 'a shape (* never around a TCheck: see Rules.normalizing *)
  | TConv : ('b -> 'a) * ('a -> ('b, string) result) * 'a shape -> 'b shape
  | TObj : 'r record_shape -> 'r shape
  | TVariant : { tag : string; cases : 'r case list } -> 'r shape
  | TLazy : 'a shape Lazy.t -> 'a shape
  | TCoerce : 'a shape -> 'a shape (* a text is read as well *)

and 'r record_shape = {
  build : source -> 'r;
  members : 'r member list;
  invariants : (('r -> bool) * string) list;
}

(* A document [may_miss] a value: in an option or a list, and in all that lies in one. Without a [fallback] the field is needed. *)
and 'a field = { key : string; item : 'a shape; fallback : 'a option; may_miss : bool }

(* where a record takes its fields from: a document, their defaults, chance *)
and source = { pull : 'a. 'a field -> 'a }

(* [omit]: a value that is stored by leaving the field out. [quoted] is the key in JSON, with its colon *)
and 'r member = Member : { field : 'a field; get : 'r -> 'a; omit : 'a -> bool; quoted : string } -> 'r member

and 'r case = Case : { name : string; body : 'a record_shape; inject : 'a -> 'r; project : 'r -> 'a option } -> 'r case

type 'a t = 'a shape

let rec case_of : type r. r case list -> r -> r case = fun cases v ->
  match cases with
  | [] -> invalid_arg "Sift.variant: no case has this value"
  | (Case c as case) :: others -> if Option.is_some (c.project v) then case else case_of others v
