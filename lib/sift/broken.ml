(* What is wrong with a value that is there already: every check it does not meet, with the place. *)

open Shape

(* the last check comes first, as everywhere *)
let of_check hint msg = { path = []; msg; code = code_of_hint hint; params = params_of_hint hint }
let beside name = function [] -> [] | errors -> List.map (at name) errors

let not_finite = err ~code:"finite" [] "must be a finite number"

let rec normalized : type a. a shape -> a -> a = fun shape v ->
  match shape with
  | TNorm (f, inner) -> f (normalized inner v)
  | TCheck (_, _, _, inner) | TCoerce inner -> normalized inner v
  | TLazy shape -> normalized (Lazy.force shape) v
  | _ -> v

let rec value : type a. a shape -> a -> error list = fun shape v ->
  match shape with
  | TString | TInt | TBool | TDate | TId | TBson | TUnit -> []
  | TFloat { allow_nonfinite } -> if allow_nonfinite || Float.is_finite v then [] else [ not_finite ]
  | TList item -> items item 0 v
  | TOption item -> ( match v with Some v -> value item v | None -> [])
  | TMap item -> List.concat_map (fun (key, v) -> beside key (value item v)) v
  | TCheck (holds, msg, hint, inner) ->
    let errors = value inner v in
    if holds (normalized inner v) then errors else of_check hint msg :: errors
  | TNorm (f, inner) -> value inner (f v)
  | TConv (to_inner, _, inner) -> value inner (to_inner v)
  | TObj record -> fields record v
  | TVariant { cases; _ } ->
    let (Case c) = case_of cases v in
    fields c.body (Option.get (c.project v))
  | TLazy shape -> value (Lazy.force shape) v
  | TCoerce inner -> value inner v

and items : type a. a shape -> int -> a list -> error list = fun item i -> function
  | [] -> []
  | v :: others -> (
    match value item v with
    | [] -> items item (i + 1) others
    | errors -> beside (string_of_int i) errors @ items item (i + 1) others)

and fields : type r. r record_shape -> r -> error list = fun record v ->
  let rec go = function
    | [] -> invariants record v
    | Member m :: others -> (
      match value m.field.item (m.get v) with [] -> go others | errors -> beside m.field.key errors @ go others)
  in
  go record.members

and invariants : type r. r record_shape -> r -> error list = fun record v ->
  match record.invariants with
  | [] -> []
  | all -> List.filter_map (fun (holds, msg) -> if holds v then None else Some (of_check H_none msg)) all
