(* What a command says, each part of the kind that it has to be. *)

open Query

type t = Bson.t

let wrong name (v : Bson.t) wanted = Refused.refuse 14 "BSON field '%s' is the wrong type '%s', expected type '%s'" name (Schema.type_name v) wanted

let document t name : Bson.t =
  match Bson.get t name with None | Some Null -> Document [] | Some (Document _ as d) -> d | Some v -> wrong name v "object"

let document_opt t name = match document t name with Document [] -> None | d -> Some d

let whole_number name (v : Bson.t) =
  match v with
  | Int n -> n
  | Int64 n -> Int64.to_int n
  | Float f when Float.is_integer f -> int_of_float f
  | v -> wrong name v "int"

let int t name = Option.map (whole_number name) (Bson.get t name)
let int64 t name = match Bson.get t name with Some (Int64 n) -> Some n | _ -> Option.map Int64.of_int (int t name)

let flag ?(default = false) t name =
  match Bson.get t name with None | Some Null -> default | Some (Bool b) -> b | Some v -> Expr.truthy v

let list t name : Bson.t list = match Bson.get t name with None -> [] | Some (Array l) -> l | Some v -> wrong name v "array"

let text t name =
  match Bson.get t name with
  | Some (String s) -> s
  | Some v -> wrong name v "string"
  | None -> Refused.refuse 40414 "BSON field '%s' is missing but a required field" name

(* An option that would change the answer is refused, not passed over. *)
let without_let_and_collation t =
  if document t "let" <> Document [] then Refused.refuse 72 "Burrow does not have 'let' as an option";
  match Bson.get_string (document t "collation") "locale" with
  | None | Some "simple" -> ()
  | Some locale -> Refused.refuse 72 "Burrow compares text byte for byte, and has no collation %S" locale
