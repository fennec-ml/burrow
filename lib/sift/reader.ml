(* From a document to a value. What usually comes fits, so [read] stops at the first thing that does not, and builds nothing for that.
   Only then [errors] goes over the same document again and says all that is wrong with it. *)

open Shape

exception Unfit

let unfit () = raise_notrace Unfit

(* numbers and yes or no as a form or an address sends them *)
let rec of_text : type a. a shape -> string -> Bson.t = fun shape s ->
  let or_text make = function Some v -> make v | None -> Bson.String s in
  match shape with
  | TInt -> or_text Bson.int (int_of_string_opt (String.trim s))
  | TFloat _ -> or_text Bson.float (float_of_string_opt (String.trim s))
  | TBool -> Bson.Bool (match String.lowercase_ascii (String.trim s) with "true" | "1" | "on" | "yes" -> true | _ -> false)
  | TDate -> or_text Bson.date (Int64.of_string_opt (String.trim s))
  | TCheck (_, _, _, inner) -> of_text inner s
  | TNorm (_, inner) -> of_text inner s
  | TCoerce inner -> of_text inner s
  | _ -> Bson.String s

(* MongoDB has whole numbers in three types, and which one it is depends on who wrote it *)
let int_of_float f = let n = int_of_float f in if float_of_int n = f then n else unfit ()
let int_of_int64 n = let i = Int64.to_int n in if Int64.of_int i = n then i else unfit ()
let int64_of_float f = if Float.is_integer f && Float.abs f < 9.2e18 then Int64.of_float f else unfit ()

let rec read : type a. checked:bool -> a shape -> Bson.t -> a = fun ~checked shape b ->
  match shape with
  | TString -> ( match b with String s -> s | _ -> unfit ())
  | TInt -> ( match b with Int n -> n | Int64 n -> int_of_int64 n | Float f -> int_of_float f | _ -> unfit ())
  | TFloat { allow_nonfinite } -> (
    match b with
    | Float f -> if allow_nonfinite || (not checked) || Float.is_finite f then f else unfit ()
    | Int n -> float_of_int n
    | Int64 n -> Int64.to_float n
    | _ -> unfit ())
  | TBool -> ( match b with Bool v -> v | _ -> unfit ())
  | TDate -> ( match b with Date ms -> ms | Int n -> Int64.of_int n | Int64 n -> n | Float f -> int64_of_float f | _ -> unfit ())
  | TId -> ( match b with String s | Object_id s -> s | _ -> unfit ())
  | TBson -> b
  | TUnit -> ( match b with Null -> () | _ -> unfit ())
  | TList item -> ( match b with Array l -> List.map (fun b -> read ~checked item b) l | _ -> unfit ())
  | TOption item -> ( match b with Null -> None | b -> Some (read ~checked item b))
  | TMap item -> ( match b with Document l -> List.map (fun (key, b) -> (key, read ~checked item b)) l | _ -> unfit ())
  | TCheck (holds, _, _, inner) ->
    let v = read ~checked inner b in
    if checked && not (holds v) then unfit () else v
  | TNorm (f, inner) -> f (read ~checked inner b)
  | TConv (_, of_inner, inner) -> ( match of_inner (read ~checked inner b) with Ok v -> v | Error _ -> unfit ())
  | TObj record -> ( match b with Document fields -> read_record ~checked record fields | _ -> unfit ())
  | TVariant { tag; cases } -> (
    match case_in tag cases b with Some (Case c, fields) -> c.inject (read_record ~checked c.body fields) | None -> unfit ())
  | TLazy shape -> read ~checked (Lazy.force shape) b
  | TCoerce inner -> read ~checked inner (match b with String s -> of_text inner s | b -> b)

and read_record : type r. checked:bool -> r record_shape -> (string * Bson.t) list -> r = fun ~checked record fields ->
  (* Most documents have their fields in the order of the type, since this wrote them: then the next one is always the first of those that are left. *)
  let left = ref fields in
  let rec find key = function
    | (name, b) :: others -> if String.equal name key then (left := others; b) else find key others
    | [] -> raise_notrace Not_found
  in
  let take key = match !left with (name, b) :: others when String.equal name key -> left := others; b | _ -> find key fields in
  let pull : type a. a field -> a = fun f ->
    match take f.key with
    | b -> read ~checked f.item b
    | exception Not_found -> (
      match f.fallback with
      | Some v when (not checked) || Broken.value f.item v = [] -> v
      | _ -> unfit ())
  in
  let v = record.build { pull } in
  if checked && not (List.for_all (fun (holds, _) -> holds v) record.invariants) then unfit () else v

and case_in : type r. string -> r case list -> Bson.t -> (r case * (string * Bson.t) list) option = fun tag cases b ->
  match b with
  | Document fields -> (
    match Bson.field tag fields with
    | Some (String name) -> Option.map (fun case -> (case, fields)) (List.find_opt (fun (Case c) -> String.equal c.name name) cases)
    | _ -> None)
  | _ -> None

let type_name : Bson.t -> string = function
  | String _ -> "string" | Int _ | Int64 _ -> "int" | Float _ -> "float" | Bool _ -> "bool" | Document _ -> "document" | Array _ -> "array"
  | Null -> "null" | Date _ -> "date" | Object_id _ -> "objectid" | Binary _ -> "binary" | Decimal128 _ -> "decimal" | _ -> "value"

let expected what b =
  let got = type_name b in
  [ err ~code:"type" ~params:[ ("expected", what); ("got", got) ] [] (Printf.sprintf "expected %s, got %s" what got) ]

let fits shape b = match read ~checked:false shape b with v -> Some v | exception Unfit -> None

let rec errors : type a. a shape -> Bson.t -> error list = fun shape b ->
  let leaf what = match fits shape b with Some v -> Broken.value shape v | None -> expected what b in
  match shape with
  | TString -> leaf "string"
  | TInt -> leaf "int"
  | TFloat _ -> leaf "float"
  | TBool -> leaf "bool"
  | TDate -> leaf "date"
  | TId -> leaf "id (string or objectid)"
  | TBson -> []
  | TUnit -> leaf "null"
  | TList item -> (
    match b with Array l -> List.concat (List.mapi (fun i b -> Broken.beside (string_of_int i) (errors item b)) l) | b -> expected "array" b)
  | TOption item -> ( match b with Null -> [] | b -> errors item b)
  | TMap item -> (
    match b with Document l -> List.concat_map (fun (key, b) -> Broken.beside key (errors item b)) l | b -> expected "document" b)
  | TCheck (holds, msg, hint, inner) -> (
    let deeper = errors inner b in
    match fits inner b with Some v when not (holds v) -> Broken.of_check hint msg :: deeper | _ -> deeper)
  | TNorm (_, inner) -> errors inner b
  | TConv (_, of_inner, inner) -> (
    match errors inner b with
    | [] -> ( match of_inner (read ~checked:true inner b) with Ok _ -> [] | Error msg -> [ err [] msg ])
    | errors -> errors)
  | TObj record -> ( match b with Document fields -> errors_of_record record fields | b -> expected "document" b)
  | TVariant { tag; cases } -> (
    match (case_in tag cases b, b) with
    | Some (Case c, fields), _ -> errors_of_record c.body fields
    | None, Document fields ->
      let names = List.map (fun (Case c) -> c.name) cases in
      [ (match Bson.field tag fields with
         | None -> err ~code:"required" [ tag ] "is required"
         | Some _ -> at tag (Broken.of_check (H_enum names) ("must be one of: " ^ String.concat ", " names))) ]
    | None, b -> expected "document" b)
  | TLazy shape -> errors (Lazy.force shape) b
  | TCoerce inner -> errors inner (match b with String s -> of_text inner s | b -> b)

and errors_of_record : type r. r record_shape -> (string * Bson.t) list -> error list = fun record fields ->
  let of_member (Member { field = f; _ }) =
    match (Bson.field f.key fields, f.fallback) with
    | Some b, _ -> Broken.beside f.key (errors f.item b)
    | None, Some v -> Broken.beside f.key (Broken.value f.item v)
    | None, None -> [ err ~code:"required" [ f.key ] "is required" ]
  in
  let of_the_whole =
    if record.invariants = [] then []
    else match read_record ~checked:false record fields with v -> Broken.invariants record v | exception Unfit -> []
  in
  List.concat_map of_member record.members @ of_the_whole

let decode shape b = match read ~checked:true shape b with v -> Ok v | exception Unfit -> Error (errors shape b)
