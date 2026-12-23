(* JavaScript's values as OCaml sees them. js_of_ocaml writes each of these as the operator it stands for: [get v (text "a")] is
   v.a, and [meth v "f" [| x |]] is v.f(x). *)

type t

external type_of : t -> string = "caml_js_typeof"
external same : t -> t -> bool = "caml_js_strict_equals"
external is_a : t -> t -> bool = "caml_js_instanceof"
external get : t -> t -> t = "caml_js_get"
external set : t -> t -> t -> unit = "caml_js_set"
external call : t -> t array -> t = "caml_js_fun_call"
external meth : t -> string -> t array -> t = "caml_js_meth_call"
external make : t -> t array -> t = "caml_js_new"
external obj : (string * t) array -> t = "caml_js_object"

external expr : string -> t = "caml_pure_js_expr"
(** Only with a literal. *)

external any : 'a -> t = "%identity"
(** An OCaml value that JavaScript only keeps, or a function that it calls with all of its arguments. *)

external own : t -> 'a = "%identity"
(** What {!any} was given. *)

(** An OCaml string is the bytes of the text in UTF-8, one to a unit, and JavaScript's is UTF-16. *)

external text : string -> t = "caml_jsstring_of_string"
external to_text : t -> string = "caml_string_of_jsstring"
external bytes : string -> t = "caml_uint8_array_of_string"
external to_bytes : t -> string = "caml_string_of_uint8_array"
external byte_text : string -> t = "caml_jsbytes_of_string"

external bool : bool -> t = "caml_js_from_bool"
external to_bool : t -> bool = "caml_js_to_bool"
external int : int -> t = "%identity"
external to_int : t -> int = "caml_js_to_int32"
external float : float -> t = "%identity"
external to_float : t -> float = "%identity"

let undefined = expr "undefined"
let null = expr "null"
let is v kind = String.equal (type_of v) kind
let nothing v = same v undefined || same v null

(* ---- arrays and objects --------------------------------------------------------- *)

external array : t array -> t = "caml_js_from_array"
external of_list : 'a list -> t = "caml_list_to_js_array"
external to_list : t -> 'a list = "caml_list_of_js_array"

let is_array v = to_bool (meth (expr "Array") "isArray" [| v |])
let length a = to_int (get a (text "length"))
let item a i = get a (int i)
let push a v = ignore (meth a "push" [| v |])
let keys v = meth (expr "Object") "keys" [| v |]

(* one that was written as {…}, and not an instance of a class *)
let is_plain v =
  let made_by = meth (expr "Object") "getPrototypeOf" [| v |] in
  same made_by (expr "Object.prototype") || same made_by null
