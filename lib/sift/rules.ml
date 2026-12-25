(* What shapes are made with. *)

open Shape

let string = TString
let int = TInt
let float = TFloat { allow_nonfinite = false }
let float_nonfinite = TFloat { allow_nonfinite = true }
let bool = TBool
let date = TDate
let id = TId
let bson = TBson
let unit = TUnit
let list item = TList item
let option item = TOption item
let str_map item = TMap item
let conv of_inner to_inner inner = TConv (to_inner, of_inner, inner)
let map of_inner to_inner inner = conv (fun v -> Ok (of_inner v)) to_inner inner
let from_string inner = TCoerce inner

let fix make =
  let rec shape = lazy (make (TLazy shape)) in
  Lazy.force shape

(* {1 Checks} *)

let rule ?msg hint default holds inner = TCheck (holds, Option.value msg ~default, hint, inner)
let check ?(msg = "invalid value") holds inner = rule ~msg H_none "" holds inner

(* Characters and not bytes: that is what a person counts, and MongoDB in minLength. *)
let length s = String.fold_left (fun n c -> if Char.code c land 0xC0 = 0x80 then n else n + 1) 0 s
let min_len ?msg n = rule ?msg (H_min_len n) (Printf.sprintf "must be at least %d characters" n) (fun s -> length s >= n)
let max_len ?msg n = rule ?msg (H_max_len n) (Printf.sprintf "must be at most %d characters" n) (fun s -> String.length s <= n || length s <= n)
let non_empty ?msg inner = rule ?msg (H_min_len 1) "must not be empty" (fun s -> s <> "") inner
let one_of_these names = "must be one of: " ^ String.concat ", " names
let one_of ?msg names = rule ?msg (H_enum names) (one_of_these names) (fun s -> List.exists (String.equal s) names)

let enum cases =
  if cases = [] then invalid_arg "Sift.enum: no cases";
  let names = List.map fst cases in
  let name_of v = match List.find_opt (fun (_, case) -> case = v) cases with Some (name, _) -> name | None -> invalid_arg "Sift.enum: a value that is none of its cases" in
  conv (fun s -> Option.to_result ~none:(one_of_these names) (List.assoc_opt s cases)) name_of (one_of names string)

let matching ?msg default re =
  let pattern = Pattern.of_string re in
  rule ?msg (H_pattern re) default (Pattern.matches pattern)

let pattern ?msg re = matching ?msg ("must match " ^ re) re
let email ?msg inner = matching ?msg "must be a valid email address" "^[a-zA-Z0-9._%+-]+@[a-zA-Z0-9.-]+\\.[a-zA-Z][a-zA-Z]+$" inner
let url ?msg inner = matching ?msg "must be a valid URL" "^https?://[^ ]+$" inner
let slug ?msg inner = pattern ?msg "^[a-z0-9-]+$" inner

(* Checks are for the value as it is stored, in whatever order the two are written. So this goes inside of them. *)
let rec normalizing : type a. (a -> a) -> a shape -> a shape = fun f shape ->
  match shape with
  | TCheck (holds, msg, hint, inner) -> TCheck (holds, msg, hint, normalizing f inner)
  | _ -> TNorm (f, shape)

let trim inner = normalizing String.trim inner
let lowercase inner = normalizing String.lowercase_ascii inner

let min_i ?msg n = rule ?msg (H_min (float_of_int n)) (Printf.sprintf "must be ≥ %d" n) (fun v -> v >= n)
let max_i ?msg n = rule ?msg (H_max (float_of_int n)) (Printf.sprintf "must be ≤ %d" n) (fun v -> v <= n)
let positive_i ?msg inner = rule ?msg (H_min 1.) "must be positive" (fun v -> v > 0) inner
let min_f ?msg x = rule ?msg (H_min x) (Printf.sprintf "must be ≥ %g" x) (fun v -> v >= x)
let max_f ?msg x = rule ?msg (H_max x) (Printf.sprintf "must be ≤ %g" x) (fun v -> v <= x)
let positive ?msg inner = rule ?msg (H_min epsilon_float) "must be positive" (fun v -> v > 0.) inner
let non_negative ?msg inner = rule ?msg (H_min 0.) "must not be negative" (fun v -> v >= 0.) inner

(* 0.3 is a multiple of 0.1, though as doubles their quotient is not a whole number *)
let multiple_of ?msg step =
  let holds v = let times = Float.round (v /. step) in Float.abs (v -. (times *. step)) <= Float.abs v *. 1e-15 in
  rule ?msg (H_multiple_of step) (Printf.sprintf "must be a multiple of %g" step) holds

let min_items ?msg n = rule ?msg (H_min_items n) (Printf.sprintf "must have at least %d items" n) (fun l -> List.compare_length_with l n >= 0)
let max_items ?msg n = rule ?msg (H_max_items n) (Printf.sprintf "must have at most %d items" n) (fun l -> List.compare_length_with l n <= 0)
let unique_items ?msg inner = rule ?msg H_unique_items "duplicate items" (fun l -> List.compare_lengths (List.sort_uniq compare l) l = 0) inner

(* {1 Records} *)

let req key item = { key; item; fallback = None; may_miss = false }
let opt key item = { key; item = TOption item; fallback = Some None; may_miss = true }
let opt_list key item = { key; item = TList item; fallback = Some []; may_miss = true }
let dft key item v = { key; item; fallback = Some v; may_miss = false }
let doc_id = req "_id" id
let dot outer inner = { inner with key = outer.key ^ "." ^ inner.key; may_miss = outer.may_miss || inner.may_miss }

(* A field that a document may be without is left out where null or an empty list would say no more than that. *)
let rec is_null : type a. a shape -> a -> bool = fun shape v ->
  match shape with
  | TUnit -> true
  | TBson -> v = Bson.Null
  | TOption item -> ( match v with None -> true | Some v -> is_null item v)
  | TNorm (f, inner) -> is_null inner (f v)
  | TConv (to_inner, _, inner) -> is_null inner (to_inner v)
  | TCheck (_, _, _, inner) -> is_null inner v
  | TCoerce inner -> is_null inner v
  | TLazy shape -> is_null (Lazy.force shape) v
  | _ -> false

let rec is_empty_list : type a. a shape -> a -> bool = fun shape v ->
  match shape with
  | TList _ -> v = []
  | TOption item -> ( match v with None -> false | Some v -> is_empty_list item v)
  | TNorm (f, inner) -> is_empty_list inner (f v)
  | TConv (to_inner, _, inner) -> is_empty_list inner (to_inner v)
  | TCheck (_, _, _, inner) -> is_empty_list inner v
  | TCoerce inner -> is_empty_list inner v
  | TLazy shape -> is_empty_list (Lazy.force shape) v
  | _ -> false

let left_out f =
  match f.fallback with
  | None -> fun _ -> false
  | Some v when is_empty_list f.item v -> fun v -> is_null f.item v || is_empty_list f.item v
  | Some _ -> is_null f.item

let quoted key =
  let b = Buffer.create 16 in
  Json.write_text b key;
  Buffer.add_char b ':';
  Buffer.contents b

let member field get = Member { field; get; omit = left_out field; quoted = quoted field.key }
let fields members build = TObj { build; members; invariants = [] }
let pull from field = from.pull field

type ('r, 'k) builder = { take : source -> 'k; taken : 'r member list; holding : (('r -> bool) * string) list (* both backwards *) }

let record make = { take = (fun _ -> make); taken = []; holding = [] }

let field f get b =
  let take from = let make = b.take from in make (from.pull f) in
  { take; taken = member f get :: b.taken; holding = b.holding }

let checking holds msg b = { b with holding = (holds, msg) :: b.holding }
let finished b = { build = b.take; members = List.rev b.taken; invariants = List.rev b.holding }
let seal b = TObj (finished b)

(* {1 Variants} *)

let case name b ~inj ~proj = Case { name; body = finished b; inject = inj; project = proj }
let variant ~tag cases = TVariant { tag; cases }
