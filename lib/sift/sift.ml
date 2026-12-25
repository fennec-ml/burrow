include Shape
include Rules

let decode = Reader.decode
let to_bson = Writer.write
let validate shape v = match Broken.value shape v with [] -> Ok () | errors -> Error errors
let encode_checked shape v = match Broken.value shape v with [] -> Ok (to_bson shape v) | errors -> Error errors
let encode_json = Text.of_value
let json_of_bson = Text.of_bson
let decode_json shape s = match Text.read s with Ok b -> decode shape b | Error why -> Error [ err ~code:"json" [] why ]
let equal = Derived.equal
let compare = Derived.compare
let default = Derived.default

(* {1 One field} *)

let field_name f = f.key
let field_required f = Option.is_none f.fallback
let field_absent f = f.fallback
let field_may_miss f = f.may_miss
let field_left_out = left_out
let field_enc f v = to_bson f.item v
let field_elem_enc f v = match to_bson f.item [ v ] with Bson.Array [ b ] -> b | _ -> invalid_arg "Sift.field_elem_enc: no list"

let rec item_of : type a. a list shape -> a shape = function
  | TList item -> item
  | TCheck (_, _, _, inner) -> item_of inner
  | TNorm (_, inner) -> item_of inner
  | TCoerce inner -> item_of inner
  | TLazy shape -> item_of (Lazy.force shape)
  | _ -> invalid_arg "Sift.each: this is stored as something else than a list"

let each f = { key = f.key; item = item_of f.item; fallback = None; may_miss = f.may_miss }
let verdict f = function [] -> Ok () | errors -> Error (Broken.beside f.key errors)
let field_validate f v = verdict f (Broken.value f.item v)

(* what is wrong with the list itself, as that it is too long, has no path *)
let field_elem_validate f v = verdict f (List.filter (fun e -> e.path <> []) (Broken.value f.item [ v ]))

let field_get f doc =
  let only = { build = (fun from -> from.pull f); members = [ member f Fun.id ]; invariants = [] } in
  decode (TObj only) doc

(* {1 As data} *)

type view =
  | V_string
  | V_int
  | V_float
  | V_bool
  | V_date
  | V_id
  | V_bson
  | V_unit
  | V_list of view
  | V_option of view
  | V_map of view
  | V_check of hint * view
  | V_obj of (string * bool * view) list
  | V_variant of string * (string * (string * bool * view) list) list

let rec view : type a. a shape -> view = function
  | TString -> V_string
  | TInt -> V_int
  | TFloat _ -> V_float
  | TBool -> V_bool
  | TDate -> V_date
  | TId -> V_id
  | TBson -> V_bson
  | TUnit -> V_unit
  | TList item -> V_list (view item)
  | TOption item -> V_option (view item)
  | TMap item -> V_map (view item)
  | TCheck (_, _, hint, inner) -> V_check (hint, view inner)
  | TNorm (_, inner) -> view inner
  | TConv (_, _, inner) -> view inner
  | TCoerce inner -> view inner
  | TObj record -> V_obj (views record.members)
  | TVariant { tag; cases } -> V_variant (tag, List.map (fun (Case c) -> (c.name, views c.body.members)) cases)
  | TLazy _ -> V_bson (* what contains itself has no end *)

and views : type r. r member list -> (string * bool * view) list = fun members ->
  List.map (fun (Member m) -> (m.field.key, field_required m.field, view m.field.item)) members

let field_view f = view f.item

let rec field_names : type a. a shape -> string list = function
  | TObj record -> List.map (fun (Member m) -> m.field.key) record.members
  | TVariant { tag; cases } -> tag :: List.concat_map (fun (Case c) -> field_names (TObj c.body)) cases
  | TCheck (_, _, _, inner) -> field_names inner
  | TNorm (_, inner) -> field_names inner
  | TConv (_, _, inner) -> field_names inner
  | TCoerce inner -> field_names inner
  | TLazy shape -> field_names (Lazy.force shape)
  | _ -> []
