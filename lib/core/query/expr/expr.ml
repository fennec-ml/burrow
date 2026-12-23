open Refused

let missing = Fold.missing

type env = { root : Bson.t; locals : Bson.t list }
type t = env -> Bson.t
type vars = (string * Bson.t ref) list
type scope = { vars : vars; names : string list (* of the locals, innermost first *) }

let nothing v = v == missing || match v with Bson.Null -> true | _ -> false

let truthy v =
  v != missing
  && match v with Bson.Bool b -> b | Null -> false | Int n -> n <> 0 | Int64 _ | Float _ | Decimal128 _ -> Bson.as_float v <> Some 0. | _ -> true

let or_null v = if v == missing then Bson.Null else v
let kind v = if v == missing then "missing" else Schema.type_name v
let bool b = Bson.Bool b
let float f = Bson.Float f
let str s = Bson.String s

(* missing is below null, and everything else in order *)
let compare a b =
  if a == b then 0 else if a == missing then -1 else if b == missing then 1 else Bson.compare a b

(* ---- reading arguments ------------------------------------------------------------ *)

let number name v =
  match Bson.as_float v with Some f when v != missing -> f | _ -> refuse 28765 "%s only supports numeric types, not %s" name (kind v)

let whole name v =
  match Num.to_int64 v with
  | Some n when Int64.abs n < 0x40000000L -> Int64.to_int n
  | _ -> refuse 28690 "%s needs a whole number, not %s" name (kind v)

let string ?(code = 28656) name = function Bson.String s | Symbol s -> s | v -> refuse code "%s requires a string, not %s" name (kind v)
let list name = function Bson.Array l -> l | v -> refuse 28664 "The argument to %s must be an array, but was of type: %s" name (kind v)

let oid_seconds s = Int64.of_string ("0x" ^ String.sub s 0 8)

let date name = function
  | Bson.Date ms -> ms
  | Timestamp { t; _ } -> Int64.mul (Int64.of_int t) 1000L
  | Object_id s when String.length s = 24 -> Int64.mul (oid_seconds s) 1000L
  | v -> refuse 16006 "%s can't convert from BSON type %s to Date" name (kind v)

(* what the older string operators make of anything *)
let to_text = function
  | v when nothing v -> ""
  | Bson.String s | Symbol s | Decimal128 s -> s
  | Int n -> string_of_int n
  | Int64 n -> Int64.to_string n
  | Float f -> Num.float_to_string f
  | Date ms -> Calendar.iso ms
  | v -> refuse 16007 "can't convert from BSON type %s to String" (kind v)

(* ---- conversion ------------------------------------------------------------------------ *)

let fail what v = refuse 241 "Failed to convert %s '%s' to %s in $convert" (kind v) (Bson.to_string v) what

let to_whole what ~from ~below v =
  match (v : Bson.t) with
  | Bool b -> if b then 1L else 0L
  | String s -> (
    let digits = String.for_all (function '0' .. '9' | '-' | '+' -> true | _ -> false) s in
    let s = if String.starts_with ~prefix:"+" s then String.sub s 1 (String.length s - 1) else s in
    match if digits then Int64.of_string_opt s else None with Some n -> n | None -> fail what v)
  | Int n -> Int64.of_int n
  | Int64 n -> n
  | Float _ | Decimal128 _ -> (
    match Bson.as_float v with Some f when f > from -. 1. && f < below -> Int64.of_float f | _ -> fail what v)
  | _ -> fail what v

let bson_size v =
  let rec document d = List.fold_left (fun n (k, v) -> n + 2 + String.length k + value v) 5 d
  and value : Bson.t -> int = function
    | Null | Min_key | Max_key -> 0
    | Bool _ -> 1
    | Int n -> if Bson.is_int32 n then 4 else 8
    | Int64 _ | Float _ | Date _ | Timestamp _ -> 8
    | String s | Symbol s | Code s -> 5 + String.length s
    | Document d -> document d
    | Array l -> document (List.mapi (fun i v -> (string_of_int i, v)) l)
    | Object_id _ -> 12
    | Binary { data; _ } -> 5 + String.length data
    | Regex { pattern; options } -> 2 + String.length pattern + String.length options
    | Decimal128 _ -> 16
    | Code_with_scope (s, d) -> 9 + String.length s + document d
  in
  value v

let convert what (v : Bson.t) : Bson.t =
  match (what, v) with
  | "int", _ ->
    let n = to_whole what ~from:(-2147483648.) ~below:2147483648. v in
    if n < -2147483648L || n > 2147483647L then fail what v else Int (Int64.to_int n)
  | "long", Date ms -> Int64 ms
  | "long", _ -> Int64 (to_whole what ~from:(-9223372036854775808.) ~below:9223372036854775808. v)
  | "double", Bool b -> Float (if b then 1. else 0.)
  | "double", Date ms -> Float (Int64.to_float ms)
  | "double", String s -> (
    match Decimal.of_string s with Some d -> Float (Decimal.to_float d) | None -> fail what v)
  | "double", _ -> ( match Bson.as_float v with Some f -> Float f | None -> fail what v)
  | "decimal", Bool b -> Decimal128 (if b then "1" else "0")
  | "decimal", Date ms -> Decimal128 (Int64.to_string ms)
  | "decimal", String s -> (
    match Decimal.of_string s with Some d -> Decimal128 (Decimal.to_string d) | None -> fail what v)
  | "decimal", Float f -> Decimal128 (Decimal.to_string (Decimal.of_float f))
  | "decimal", _ when Num.is_number v -> Decimal128 (Decimal.to_string (Bson.decimal v))
  | "string", Bool b -> String (string_of_bool b)
  | "string", Object_id s -> String s
  | "string", Binary { data; _ } -> String (Base64.encode data)
  | "string", (String _ | Symbol _ | Int _ | Int64 _ | Float _ | Decimal128 _ | Date _) -> String (to_text v)
  | "bool", v -> Bool (match v with Bool b -> b | _ -> truthy v)
  | "date", String s -> ( match Calendar.read Calendar.utc s with Some ms -> Date ms | None -> fail what v)
  | "date", (Date _ | Timestamp _ | Object_id _) -> Date (date "$convert" v)
  | "date", (Int64 _ | Float _ | Decimal128 _) -> Date (to_whole what ~from:(-9.2e18) ~below:9.2e18 v)
  | "objectId", Object_id _ -> v
  | "objectId", String s -> (
    match Bson.object_id_of_string s with Some _ -> Object_id (String.lowercase_ascii s) | None -> fail what v)
  | "binData", Binary _ -> v
  | "binData", String s -> ( match Base64.decode s with Some data -> Binary { subtype = 0; data } | None -> fail what v)
  | "object", Document _ | "array", Array _ -> v
  | ("decimal" | "string" | "date" | "objectId" | "binData" | "object" | "array"), _ -> fail what v
  | _ -> refuse 2 "Unknown type name: %s" what

(* ---- strings ------------------------------------------------------------------------------ *)

let is_lead c = Char.code c land 0xc0 <> 0x80

let code_points s =
  let rec go i acc =
    if i >= String.length s then List.rev acc
    else
      let len = Uchar.utf_decode_length (String.get_utf_8_uchar s i) in
      go (i + len) (String.sub s i len :: acc)
  in
  go 0 []

let count_points s until =
  let n = ref 0 in
  for i = 0 to until - 1 do if is_lead s.[i] then incr n done;
  !n

(* the byte where the code point [n] begins *)
let byte_of s n =
  let rec go i left =
    if i >= String.length s then i else if not (is_lead s.[i]) then go (i + 1) left else if left = 0 then i else go (i + 1) (left - 1)
  in
  go 0 n

let find ?(from = 0) ?until s sub =
  let until = Option.value ~default:(String.length s) until and n = String.length sub in
  let rec go i = if i + n > until then -1 else if String.sub s i n = sub then i else go (i + 1) in
  go (max 0 from)

let split s sep =
  let rec go from = match find ~from s sep with -1 -> [ String.sub s from (String.length s - from) ] | i -> String.sub s from (i - from) :: go (i + String.length sep) in
  go 0

let blanks =
  [ "\000"; " "; "\t"; "\n"; "\011"; "\012"; "\r"; "\u{a0}"; "\u{1680}" ]
  @ List.init 11 (fun i -> let b = Buffer.create 3 in Buffer.add_utf_8_uchar b (Uchar.of_int (0x2000 + i)); Buffer.contents b)

let trim ~left ~right chars s =
  let rec drop = function c :: rest when List.mem c chars -> drop rest | l -> l in
  let l = code_points s in
  let l = if left then drop l else l in
  String.concat "" (if right then List.rev (drop (List.rev l)) else l)

(* ---- numbers ---------------------------------------------------------------------------------- *)

let round_to mode places (v : Bson.t) : Bson.t =
  let rounded d = Decimal.round mode ~places d in
  match v with
  | Decimal128 _ -> Decimal128 (Decimal.to_string (rounded (Bson.decimal v)))
  | Float f when Float.is_finite f ->
    if places = 0 then
      Float (match mode with `Down -> Float.trunc f | `Floor -> floor f | `Ceil -> ceil f
                           | `Even -> let r = Float.round f in if Float.abs (f -. Float.trunc f) = 0.5 then 2. *. Float.round (f /. 2.) else r)
    else Float (Decimal.to_float (rounded (Decimal.of_float ~digits:17 f)))
  | (Int _ | Int64 _) when places < 0 -> (
    match Int64.of_float (Decimal.to_float (rounded (Bson.decimal v))) with n -> (match v with Int _ -> Num.of_int64 n | _ -> Int64 n))
  | v -> v

let rec take n = function x :: l when n > 0 -> x :: take (n - 1) l | _ -> []
let rec drop n = function _ :: l when n > 0 -> drop (n - 1) l | l -> l
let gather (fold : Fold.t) l = List.iter fold.add l; fold.result ()

(* ---- paths ---------------------------------------------------------------------------------------- *)

(* through arrays: the value from each document in them *)
let rec walk path (v : Bson.t) =
  match path with
  | [] -> v
  | name :: rest -> (
    match v with
    | Document d -> ( match Bson.field name d with Some v -> walk rest v | None -> missing)
    | Array l ->
      Array (List.filter_map (function Bson.Document _ as d -> (match walk path d with v when v == missing -> None | v -> Some v) | _ -> None) l)
    | _ -> missing)

let field_path s =
  let parts = String.split_on_char '.' s in
  if List.mem "" parts then refuse 15998 "FieldPath field names may not be empty strings: '%s'" s;
  if List.exists Bson.is_operator_key parts then refuse 16410 "FieldPath field names may not start with '$'. Consider using $getField or $setField.";
  parts

let set_field name v d =
  if v == missing then List.remove_assoc name d
  else if List.mem_assoc name d then List.map (fun (k, w) -> (k, if k = name then v else w)) d
  else d @ [ (name, v) ]

module Set = Fold.Table

let table l =
  let t = Set.create 16 in
  List.iter (fun v -> Set.replace t v ()) l;
  t

(* ---- compiling --------------------------------------------------------------------------------------- *)

let rec build scope (e : Bson.t) : t =
  match e with
  | String s when String.starts_with ~prefix:"$$" s -> variable scope (String.sub s 2 (String.length s - 2))
  | String s when String.length s > 0 && s.[0] = '$' -> (
    match field_path (String.sub s 1 (String.length s - 1)) with
    | [ name ] -> fun env -> ( match Bson.get env.root name with Some v -> v | None -> missing)
    | path -> fun env -> walk path env.root)
  | Document [ (op, arg) ] when Bson.is_operator_key op -> operator scope op arg
  | Document fields ->
    let fields =
      List.map
        (fun (k, v) ->
          if Bson.is_operator_key k then refuse 15983 "an object with the operator %s must have exactly that one field" k;
          if String.contains k '.' then refuse 16405 "FieldPath field names may not contain '.': %s" k;
          (k, build scope v))
        fields
    in
    fun env -> Document (List.filter_map (fun (k, e) -> match e env with v when v == missing -> None | v -> Some (k, v)) fields)
  | Array l ->
    let l = List.map (build scope) l in
    fun env -> Array (List.map (fun e -> or_null (e env)) l)
  | v -> fun _ -> v

and variable scope s =
  let name, path =
    match String.index_opt s '.' with
    | None -> (s, [])
    | Some i -> (String.sub s 0 i, field_path (String.sub s (i + 1) (String.length s - i - 1)))
  in
  let rec depth i = function [] -> None | n :: _ when n = name -> Some i | _ :: rest -> depth (i + 1) rest in
  let value : t =
    match (depth 0 scope.names, List.assoc_opt name scope.vars, name) with
    | Some 0, _, _ -> fun env -> List.hd env.locals
    | Some i, _, _ -> fun env -> List.nth env.locals i
    | None, Some cell, _ -> fun _ -> !cell
    | None, None, ("ROOT" | "CURRENT") -> fun env -> env.root
    | None, None, "REMOVE" -> fun _ -> missing
    | None, None, "NOW" -> fun _ -> Date (!Calendar.now ())
    | None, None, ("DESCEND" | "PRUNE" | "KEEP") -> fun _ -> String name
    | _ -> refuse 17276 "Use of undefined variable: %s" name
  in
  if path = [] then value else fun env -> walk path (value env)

and operator scope op arg : t =
  let build e = build scope e in
  let bound names e = build_with scope names e in
  let args = match arg with Array l -> l | v -> [ v ] in
  let arity n = refuse 16020 "Expression %s takes exactly %d arguments. %d were passed in." op n (List.length args) in
  let one () = match args with [ a ] -> build a | _ -> arity 1 in
  let two () = match args with [ a; b ] -> (build a, build b) | _ -> arity 2 in
  let all () = List.map build args in
  let unary (f : Bson.t -> Bson.t) : t = let a = one () in fun env -> f (a env) in
  let unary_null (f : Bson.t -> Bson.t) : t = unary (fun v -> if nothing v then Null else f v) in
  let binary (f : Bson.t -> Bson.t -> Bson.t) : t = let a, b = two () in fun env -> let a = a env in f a (b env) in
  let binary_null (f : Bson.t -> Bson.t -> Bson.t) : t = binary (fun a b -> if nothing a || nothing b then Null else f a b) in
  (* arguments by name *)
  let named known =
    match arg with
    | Document d ->
      List.iter (fun (k, _) -> if not (List.mem k known) then refuse 28646 "Unrecognized parameter to %s: %s" op k) d;
      fun key -> Bson.field key d
    | _ -> refuse 28646 "%s only supports an object as its argument" op
  in
  let need part key = match part key with Some v -> v | None -> refuse 28648 "Missing '%s' parameter to %s" key op in
  let optional part key = match part key with Some v -> build v | None -> fun _ -> missing in
  let math f = unary_null (fun v -> let x = number op v in float (f x)) in
  let math_in low high f =
    math (fun x -> if x < low || x > high then refuse 50989 "cannot apply %s to %s, value must be in [%g,%g]" op (Num.float_to_string x) low high else f x)
  in
  let comparison test = binary (fun a b -> bool (test (compare a b))) in
  let folding fold =
    match args with
    | [ a ] ->
      let a = build a in
      fun env -> ( match a env with Array l -> gather (fold ()) l | v -> gather (fold ()) [ v ])
    | _ ->
      let l = all () in
      fun env -> gather (fold ()) (List.map (fun e -> e env) l)
  in
  let first_or_last pick : t = unary_null (function Array [] -> missing | Array l -> pick l | v -> refuse 28689 "%s's argument must be an array, but is %s" op (kind v)) in
  let n_of make =
    let part = named [ "input"; "n" ] in
    let input = build (need part "input") and n = build (need part "n") in
    fun env ->
      let n = whole op (n env) in
      if n < 1 then refuse 5787908 "'n' must be greater than 0";
      gather (make n ()) (list op (input env))
  in
  let bits f start =
    let l = all () in
    fun env ->
      List.fold_left
        (fun acc e ->
          match (acc, e env) with
          | Bson.Null, _ -> Bson.Null
          | _, v when nothing v -> Null
          | Int a, Bson.Int b -> Int (Int64.to_int (f (Int64.of_int a) (Int64.of_int b)))
          | (Int _ | Int64 _), ((Int _ | Int64 _) as b) -> Int64 (f (Option.get (Num.to_int64 acc)) (Option.get (Num.to_int64 b)))
          | _, v -> refuse 14 "%s only supports int and long operands, not %s" op (kind v))
        (Bson.Int start) l
  in
  let sets (f : Bson.t list -> Bson.t list -> Bson.t) = binary_null (fun a b -> f (list op a) (list op b)) in
  (* the parts of a date, with or without a time zone *)
  let zone = function
    | None -> fun _ -> Some Calendar.utc
    | Some (Bson.String s) when not (Bson.is_operator_key s) ->
      let z = Calendar.zone s in
      fun _ -> Some z
    | Some e -> let e = build e in fun env -> ( match e env with v when nothing v -> None | v -> Some (Calendar.zone (string op v)))
  in
  let date_part f : t =
    let when_, tz =
      match arg with
      | Document d when List.mem_assoc "date" d -> let part = named [ "date"; "timezone" ] in (need part "date", part "timezone")
      | Array [ v ] | v -> (v, None)
    in
    let when_ = build when_ and zone = zone tz in
    fun env -> match (when_ env, zone env) with v, _ when nothing v -> Null | _, None -> Null | v, Some z -> f z (date op v)
  in
  let part f = date_part (fun z ms -> Int (f (Calendar.parts z ms))) in
  let unit_of part = let e = build (need part "unit") in fun env -> ( match e env with v when nothing v -> None | v -> Some (Calendar.unit_ (string op v))) in
  let week_start part =
    let e = optional part "startOfWeek" in
    fun env ->
      match e env with
      | v when nothing v -> 0
      | v -> (
        let s = String.lowercase_ascii (string op v) in
        let days = [ "sunday"; "monday"; "tuesday"; "wednesday"; "thursday"; "friday"; "saturday" ] in
        match List.find_index (fun d -> d = s || String.sub d 0 3 = s) days with Some i -> i | None -> refuse 9 "unknown day of week value: %s" s)
  in
  let date_add sign : t =
    let part = named [ "startDate"; "unit"; "amount"; "timezone" ] in
    let start = build (need part "startDate") and unit_ = unit_of part and amount = build (need part "amount") and zone = zone (part "timezone") in
    fun env ->
      match (start env, unit_ env, amount env, zone env) with
      | s, Some u, n, Some z when not (nothing s || nothing n) -> (
        match Num.to_int64 n with
        | Some n -> Date (Calendar.add z u (Int64.mul sign n) (date op s))
        | None -> refuse 5166405 "%s expects integer amount of time units" op)
      | _ -> Null
  in
  let regex (f : Pattern.t -> string -> Bson.t) : t =
    let part = named [ "input"; "regex"; "options" ] in
    let input = build (need part "input") and options = optional part "options" and regex = need part "regex" in
    let compile r o =
      match (r : Bson.t) with
      | String s -> Pattern.compile ?options:(if nothing o then None else Some (string op o)) s
      | Regex { pattern; options } -> Pattern.compile ~options:(if nothing o then options else string op o) pattern
      | v -> refuse 51105 "%s needs 'regex' to be of type string or regex, not %s" op (kind v)
    in
    let regex =
      match (regex, part "options") with
      | (String s as r), (None | Some (String _) as o) when not (Bson.is_operator_key s) ->
        let p = compile r (Option.value ~default:missing o) in fun _ -> Some p
      | (Regex _ as r), None -> let p = compile r missing in fun _ -> Some p
      | r, _ -> let r = build r in fun env -> ( match r env with v when nothing v -> None | v -> Some (compile v (options env)))
    in
    fun env ->
      match (input env, regex env) with
      | s, Some p when not (nothing s) -> f p (string op s)
      | _ -> f (Pattern.compile "a^") ""
  in
  let found s caps : Bson.t =
    let text = function -1, _ -> Bson.Null | a, b -> str (String.sub s a (b - a)) in
    Document
      [ ("match", text caps.(0)); ("idx", Int (count_points s (fst caps.(0)))); ("captures", Array (List.tl (List.map text (Array.to_list caps)))) ]
  in
  let sub_string ~points : t =
    match all () with
    | [ s; from; len ] ->
      fun env ->
        let s = to_text (s env) in
        let from = whole op (from env) and len = whole op (len env) in
        let n = String.length s in
        if from < 0 then if points then refuse 34452 "%s: starting index must be non-negative" op else str ""
        else
          let first = if points then byte_of s from else min from n in
          let last =
            if len < 0 then n else if points then byte_of s (from + len) else min n (first + len)
          in
          let inside at = at < n && not (is_lead s.[at]) in
          if inside first then refuse 28656 "%s: Invalid range, starting index is a UTF-8 continuation byte." op;
          if inside last then refuse 28657 "%s: Invalid range, ending index is in the middle of a UTF-8 character." op;
          str (String.sub s first (last - first))
    | _ -> arity 3
  in
  let index_of ~points : t =
    match all () with
    | s :: sub :: bounds when List.length bounds <= 2 ->
      fun env ->
        let s = s env in
        if nothing s then Null
        else
          let s = string op s and sub = string op (sub env) in
          let bounds = List.map (fun e -> let n = whole op (e env) in if n < 0 then refuse 40097 "%s requires non-negative bounds" op else n) bounds in
          let length = if points then count_points s (String.length s) else String.length s in
          let at n = if points then byte_of s n else n in
          let from = match bounds with n :: _ -> n | [] -> 0 and until = match bounds with [ _; n ] -> min n length | _ -> length in
          if from > until then Int (-1)
          else ( match find ~from:(at from) ~until:(at until) s sub with -1 -> Int (-1) | i -> Int (if points then count_points s i else i))
    | _ -> refuse 28667 "Expression %s takes at least 2 arguments, and at most 4" op
  in
  let trimming ~left ~right : t =
    let part = named [ "input"; "chars" ] in
    let input = build (need part "input") and chars = Option.map build (part "chars") in
    fun env ->
      match (input env, Option.map (fun e -> e env) chars) with
      | s, _ when nothing s -> Null
      | _, Some c when nothing c -> Null
      | s, chars -> str (trim ~left ~right (match chars with None -> blanks | Some c -> code_points (string op c)) (string op s))
  in
  let replacing f : t =
    let part = named [ "input"; "find"; "replacement" ] in
    let input = build (need part "input") and find = build (need part "find") and by = build (need part "replacement") in
    fun env ->
      let a = input env and b = find env and c = by env in
      if nothing a || nothing b || nothing c then Null else str (f (string op a) (string op b) (string op c))
  in
  let to_type name = unary_null (convert name) in
  match op with
  | "$literal" | "$const" -> fun _ -> arg
  (* arithmetic *)
  | "$add" ->
    let l = all () in
    fun env ->
      let l = List.map (fun e -> e env) l in
      if List.exists nothing l then Null
      else
        let dates, numbers = List.partition (function Bson.Date _ -> true | _ -> false) l in
        List.iter (fun v -> if not (Num.is_number v) then refuse 14 "$add only supports numeric or date types, not %s" (kind v)) numbers;
        let total = gather (Fold.sum ()) numbers in
        (match dates with
         | [] -> total
         | [ Date ms ] -> Date (Int64.add ms (Int64.of_float (Float.round (number op total))))
         | _ -> refuse 16612 "only one date allowed in an $add expression")
  | "$subtract" ->
    binary_null (fun a b ->
        match (a, b) with
        | Date a, Date b -> Int64 (Int64.sub a b)
        | Date a, b when Num.is_number b -> Date (Int64.sub a (Int64.of_float (Float.round (number op b))))
        | a, b when Num.is_number a && Num.is_number b -> (
          match Num.sub a b with Some v -> v | None -> float (number op a -. number op b))
        | a, b -> refuse 14 "can't $subtract %s from %s" (kind b) (kind a))
  | "$multiply" ->
    let l = all () in
    fun env ->
      let l = List.map (fun e -> e env) l in
      if List.exists nothing l then Null
      else
        List.fold_left
          (fun acc v ->
            if not (Num.is_number v) then refuse 14 "$multiply only supports numeric types, not %s" (kind v);
            match Num.mul acc v with Some r -> r | None -> float (number op acc *. number op v))
          (Bson.Int 1) l
  | "$divide" ->
    binary_null (fun a b ->
        let x = number op a and y = number op b in
        if y = 0. then refuse 2 "can't $divide by zero";
        match (a, b) with
        | Decimal128 _, _ | _, Decimal128 _ -> Decimal128 (Decimal.to_string (Decimal.div (Bson.decimal a) (Bson.decimal b)))
        | _ -> float (x /. y))
  | "$mod" ->
    binary_null (fun a b ->
        let x = number op a and y = number op b in
        if y = 0. then refuse 16610 "can't $mod by zero";
        match (a, b) with
        | Int a, Int b -> Int (a mod b)
        | (Int _ | Int64 _), (Int _ | Int64 _) -> Int64 (Int64.rem (Option.get (Num.to_int64 a)) (Option.get (Num.to_int64 b)))
        | Decimal128 _, _ | _, Decimal128 _ ->
          let a = Bson.decimal a and b = Bson.decimal b in
          let q = Decimal.round `Down ~places:0 (Decimal.div a b) in
          Decimal128 (Decimal.to_string (Decimal.add a (Decimal.neg (Decimal.mul q b))))
        | _ -> float (Float.rem x y))
  | "$abs" ->
    unary_null (fun v ->
        match v with
        | Int n -> Num.of_int64 (Int64.abs (Int64.of_int n))
        | Int64 n -> if n = Int64.min_int then refuse 28680 "can't take $abs of long long min" else Int64 (Int64.abs n)
        | Decimal128 s -> Decimal128 (if String.starts_with ~prefix:"-" s then String.sub s 1 (String.length s - 1) else s)
        | v -> float (Float.abs (number op v)))
  | "$ceil" -> unary_null (fun v -> ignore (number op v); round_to `Ceil 0 v)
  | "$floor" -> unary_null (fun v -> ignore (number op v); round_to `Floor 0 v)
  | "$round" | "$trunc" -> (
    let mode = if op = "$round" then `Even else `Down in
    let round v places = if nothing v || nothing places then Bson.Null else (ignore (number op v); round_to mode (whole op places) v) in
    match all () with
    | [ v ] -> fun env -> round (v env) (Int 0)
    | [ v; places ] -> fun env -> round (v env) (places env)
    | _ -> arity 2)
  | "$sqrt" -> math (fun x -> if x < 0. then refuse 28714 "$sqrt's argument must be greater than or equal to 0" else sqrt x)
  | "$exp" -> math exp
  | "$ln" -> math (fun x -> if x <= 0. then refuse 28766 "$ln's argument must be a positive number" else log x)
  | "$log10" -> math (fun x -> if x <= 0. then refuse 28761 "$log10's argument must be a positive number" else log10 x)
  | "$log" ->
    binary_null (fun a b ->
        let x = number op a and base = number op b in
        if x <= 0. then refuse 28758 "$log's argument must be a positive number";
        if base <= 0. || base = 1. then refuse 28759 "$log's base must be a positive number not equal to 1";
        float (Float.log2 x /. Float.log2 base))
  | "$pow" ->
    binary_null (fun a b ->
        let x = number op a and y = number op b in
        if x = 0. && y < 0. then refuse 28764 "$pow cannot take a base of 0 and a negative exponent";
        let r = Float.pow x y in
        match (a, b) with
        | (Int _ | Int64 _), (Int _ | Int64 _) when y >= 0. && Float.abs r < 9e15 ->
          let n = Int64.of_float r in
          (match (a, b) with Int _, Int _ -> Num.of_int64 n | _ -> Int64 n)
        | Decimal128 _, _ | _, Decimal128 _ -> Decimal128 (Decimal.to_string (Decimal.of_float r))
        | _ -> float r)
  | "$sin" -> math sin
  | "$cos" -> math cos
  | "$tan" -> math tan
  | "$asin" -> math_in (-1.) 1. asin
  | "$acos" -> math_in (-1.) 1. acos
  | "$atan" -> math atan
  | "$atan2" -> binary_null (fun a b -> let y = number op a in float (atan2 y (number op b)))
  | "$sinh" -> math sinh
  | "$cosh" -> math cosh
  | "$tanh" -> math tanh
  | "$asinh" -> math Float.asinh
  | "$acosh" -> math_in 1. Float.infinity Float.acosh
  | "$atanh" -> math_in (-1.) 1. Float.atanh
  | "$degreesToRadians" -> math (fun x -> x *. Float.pi /. 180.)
  | "$radiansToDegrees" -> math (fun x -> x *. 180. /. Float.pi)
  | "$bitAnd" -> bits Int64.logand (-1)
  | "$bitOr" -> bits Int64.logor 0
  | "$bitXor" -> bits Int64.logxor 0
  | "$bitNot" -> unary_null (function Int n -> Int (lnot n) | Int64 n -> Int64 (Int64.lognot n) | v -> refuse 28765 "$bitNot only supports int and long, not: %s." (kind v))
  | "$rand" -> fun _ -> float (Id.random ())
  (* comparison and logic *)
  | "$eq" -> comparison (fun c -> c = 0)
  | "$ne" -> comparison (fun c -> c <> 0)
  | "$gt" -> comparison (fun c -> c > 0)
  | "$gte" -> comparison (fun c -> c >= 0)
  | "$lt" -> comparison (fun c -> c < 0)
  | "$lte" -> comparison (fun c -> c <= 0)
  | "$cmp" -> binary (fun a b -> let c = compare a b in Int (if c < 0 then -1 else if c > 0 then 1 else 0))
  | "$and" -> let l = all () in fun env -> bool (List.for_all (fun e -> truthy (e env)) l)
  | "$or" -> let l = all () in fun env -> bool (List.exists (fun e -> truthy (e env)) l)
  | "$not" -> unary (fun v -> bool (not (truthy v)))
  | "$cond" ->
    let test, yes, no =
      match arg with
      | Array [ a; b; c ] -> (build a, build b, build c)
      | Document _ -> let part = named [ "if"; "then"; "else" ] in (build (need part "if"), build (need part "then"), build (need part "else"))
      | _ -> arity 3
    in
    fun env -> if truthy (test env) then yes env else no env
  | "$ifNull" -> (
    match List.rev_map build args with
    | last :: (_ :: _ as others) ->
      let others = List.rev others in
      fun env ->
        let rec go = function [] -> last env | e :: rest -> ( match e env with v when nothing v -> go rest | v -> v) in
        go others
    | _ -> refuse 1257300 "$ifNull needs at least two arguments")
  | "$switch" ->
    let part = named [ "branches"; "default" ] in
    let branches =
      match part "branches" with
      | Some (Array (_ :: _ as l)) ->
        List.map (fun b -> match (Bson.get b "case", Bson.get b "then") with Some c, Some t -> (build c, build t) | _ -> refuse 40067 "$switch requires each branch have a 'case' and a 'then'") l
      | _ -> refuse 40068 "$switch requires at least one branch."
    in
    let default = Option.map build (part "default") in
    fun env ->
      (match (List.find_opt (fun (case, _) -> truthy (case env)) branches, default) with
       | Some (_, e), _ | None, Some e -> e env
       | None, None -> refuse 40069 "$switch could not find a matching branch for an input, and no default was specified.")
  | "$let" ->
    let part = named [ "vars"; "in" ] in
    let vars = match need part "vars" with Document d -> d | _ -> refuse 16876 "invalid parameter: expected an object (vars)" in
    let values = List.map (fun (_, v) -> build v) vars in
    let body = bound (List.map fst vars) (need part "in") in
    fun env -> body { env with locals = List.map (fun e -> e env) values @ env.locals }
  (* strings *)
  | "$concat" ->
    let l = all () in
    fun env ->
      let rec go acc = function
        | [] -> str (String.concat "" (List.rev acc))
        | e :: rest -> (
          match e env with
          | v when nothing v -> Bson.Null
          | Bson.String s -> go (s :: acc) rest
          | v -> refuse 16702 "$concat only supports strings, not %s" (kind v))
      in
      go [] l
  | "$toLower" -> unary (fun v -> str (String.lowercase_ascii (to_text v)))
  | "$toUpper" -> unary (fun v -> str (String.uppercase_ascii (to_text v)))
  | "$strcasecmp" ->
    binary (fun a b -> let up v = String.uppercase_ascii (to_text v) in let c = String.compare (up a) (up b) in Int (if c < 0 then -1 else if c > 0 then 1 else 0))
  | "$strLenBytes" -> unary (fun v -> Int (String.length (string ~code:34473 op v)))
  | "$strLenCP" -> unary (fun v -> let s = string ~code:34471 op v in Int (count_points s (String.length s)))
  | "$substr" | "$substrBytes" -> sub_string ~points:false
  | "$substrCP" -> sub_string ~points:true
  | "$indexOfBytes" -> index_of ~points:false
  | "$indexOfCP" -> index_of ~points:true
  | "$split" ->
    binary_null (fun s sep ->
        let s = string op s and sep = string op sep in
        if sep = "" then refuse 40087 "$split requires a non-empty separator";
        Array (List.map str (split s sep)))
  | "$trim" -> trimming ~left:true ~right:true
  | "$ltrim" -> trimming ~left:true ~right:false
  | "$rtrim" -> trimming ~left:false ~right:true
  | "$replaceOne" ->
    replacing (fun s sub by ->
        match find s sub with -1 -> s | i -> String.sub s 0 i ^ by ^ String.sub s (i + String.length sub) (String.length s - i - String.length sub))
  | "$replaceAll" -> replacing (fun s sub by -> if sub = "" then s else String.concat by (split s sub))
  | "$regexMatch" -> regex (fun p s -> bool (Pattern.matches p s))
  | "$regexFind" -> regex (fun p s -> match Pattern.exec p ~from:0 s with Some caps -> found s caps | None -> Null)
  | "$regexFindAll" ->
    regex (fun p s ->
        let rec go from =
          if from > 0 && from >= String.length s then []
          else
            match Pattern.exec p ~from s with
            | None -> []
            | Some caps ->
              let a, b = caps.(0) in
              let next = if b > a then b else let rec skip i = if i < String.length s && not (is_lead s.[i]) then skip (i + 1) else i in skip (b + 1) in
              found s caps :: go next
        in
        Array (go 0))
  (* arrays *)
  | "$size" -> unary (function Array l -> Int (List.length l) | v -> refuse 17124 "The argument to $size must be an array, but was of type: %s" (kind v))
  | "$isArray" -> unary (function Array _ -> bool true | _ -> bool false)
  | "$arrayElemAt" ->
    binary_null (fun a i ->
        let l = list op a and i = whole op i in
        let i = if i < 0 then List.length l + i else i in
        if i < 0 then missing else Option.value ~default:missing (List.nth_opt l i))
  | "$first" -> first_or_last List.hd
  | "$last" -> first_or_last (fun l -> List.nth l (List.length l - 1))
  | "$concatArrays" ->
    let l = all () in
    fun env ->
      let l = List.map (fun e -> e env) l in
      if List.exists nothing l then Null else Array (List.concat_map (list op) l)
  | "$reverseArray" -> unary_null (fun v -> Array (List.rev (list op v)))
  | "$in" -> binary (fun v l -> match l with Array l -> bool (List.exists (fun x -> compare v x = 0) l) | l -> refuse 40081 "$in requires an array as a second argument, found: %s" (kind l))
  | "$indexOfArray" -> (
    match all () with
    | l :: v :: bounds when List.length bounds <= 2 ->
      fun env ->
        let l = l env in
        if nothing l then Null
        else
          let l = list op l and v = v env in
          let bounds = List.map (fun e -> whole op (e env)) bounds in
          let from = match bounds with n :: _ -> n | [] -> 0 and until = match bounds with [ _; n ] -> n | _ -> max_int in
          let rec go i = function [] -> -1 | x :: rest -> if i >= from && i < until && compare x v = 0 then i else go (i + 1) rest in
          Int (go 0 l)
    | _ -> refuse 28667 "Expression $indexOfArray takes at least 2 arguments, and at most 4")
  | "$slice" -> (
    let cut l from n =
      let len = List.length l in
      let from = if from < 0 then max 0 (len + from) else from in
      Bson.Array (take n (drop from l))
    in
    match all () with
    | [ l; n ] ->
      fun env ->
        let l = l env and n = n env in
        if nothing l || nothing n then Null
        else
          let l = list op l and n = whole op n in
          if n >= 0 then cut l 0 n else cut l n (-n)
    | [ l; from; n ] ->
      fun env ->
        let l = l env and from = from env and n = n env in
        if nothing l || nothing from || nothing n then Null
        else
          let l = list op l and n = whole op n in
          if n <= 0 then refuse 28729 "Third argument to $slice must be positive";
          cut l (whole op from) n
    | _ -> refuse 28667 "Expression $slice takes at least 2 arguments, and at most 3")
  | "$range" -> (
    let range a b step =
      if step = 0 then refuse 34449 "$range requires a non-zero step value";
      let rec go i acc = if (step > 0 && i >= b) || (step < 0 && i <= b) then List.rev acc else go (i + step) (Bson.Int i :: acc) in
      Bson.Array (go a [])
    in
    match all () with
    | [ a; b ] -> fun env -> let a = whole op (a env) in range a (whole op (b env)) 1
    | [ a; b; s ] -> fun env -> let a = whole op (a env) in let b = whole op (b env) in range a b (whole op (s env))
    | _ -> refuse 28667 "Expression $range takes at least 2 arguments, and at most 3")
  | "$filter" ->
    let part = named [ "input"; "as"; "cond"; "limit" ] in
    let input = build (need part "input") and cond = bound [ name_of part "as" ] (need part "cond") and limit = optional part "limit" in
    fun env ->
      (match input env with
       | v when nothing v -> Null
       | v ->
         let kept = List.filter (fun x -> truthy (cond { env with locals = x :: env.locals })) (list op v) in
         (match limit env with
          | v when nothing v -> Array kept
          | n -> let n = whole op n in if n < 1 then refuse 327392 "$filter: limit must be greater than 0" else Array (take n kept)))
  | "$map" ->
    let part = named [ "input"; "as"; "in" ] in
    let input = build (need part "input") and body = bound [ name_of part "as" ] (need part "in") in
    fun env -> ( match input env with v when nothing v -> Null | v -> Array (List.map (fun x -> or_null (body { env with locals = x :: env.locals })) (list op v)))
  | "$reduce" ->
    let part = named [ "input"; "initialValue"; "in" ] in
    let input = build (need part "input") and start = build (need part "initialValue") and body = bound [ "value"; "this" ] (need part "in") in
    fun env ->
      (match input env with
       | v when nothing v -> Null
       | v -> List.fold_left (fun acc x -> body { env with locals = acc :: x :: env.locals }) (start env) (list op v))
  | "$zip" ->
    let part = named [ "inputs"; "useLongestLength"; "defaults" ] in
    let inputs = build (need part "inputs") and defaults = optional part "defaults" in
    let longest = part "useLongestLength" = Some (Bool true) in
    if part "defaults" <> None && not longest then refuse 34466 "cannot specify defaults unless useLongestLength is true";
    fun env ->
      let l = list op (inputs env) in
      if List.exists nothing l then Null
      else
        let l = List.map (list op) l in
        let defaults = match defaults env with v when nothing v -> List.map (fun _ -> Bson.Null) l | v -> list op v in
        if List.compare_lengths defaults l <> 0 then refuse 34467 "defaults and inputs must have the same length";
        let rec go l =
          if (if longest then List.for_all else List.exists) (fun l -> l = []) l then []
          else Bson.Array (List.map2 (fun l d -> match l with x :: _ -> x | [] -> d) l defaults) :: go (List.map (function _ :: r -> r | [] -> []) l)
        in
        Array (go l)
  | "$sortArray" ->
    let part = named [ "input"; "sortBy" ] in
    let input = build (need part "input") in
    let sort =
      match need part "sortBy" with
      | Document _ as d -> Sorter.(sort (compile d))
      | v -> ( match Bson.as_float v with
        | Some 1. -> List.stable_sort Bson.compare
        | Some -1. -> List.stable_sort (fun a b -> Bson.compare b a)
        | _ -> refuse 2942507 "The $sort element value must be either 1 or -1")
    in
    fun env -> ( match input env with v when nothing v -> Null | v -> Array (sort (list op v)))
  | "$arrayToObject" ->
    unary_null (fun v ->
        let pair (v : Bson.t) =
          match v with
          | Array [ String k; v ] | Document [ ("k", String k); ("v", v) ] | Document [ ("v", v); ("k", String k) ] -> (k, v)
          | _ -> refuse 40398 "$arrayToObject requires pairs of a string and a value"
        in
        Document (List.fold_left (fun d (k, v) -> set_field k v d) [] (List.map pair (list op v))))
  | "$objectToArray" ->
    unary_null (function
      | Document d -> Array (List.map (fun (k, v) -> Bson.Document [ ("k", str k); ("v", v) ]) d)
      | v -> refuse 40390 "$objectToArray requires a document input, found: %s" (kind v))
  | "$mergeObjects" -> folding Fold.merge
  | "$getField" ->
    let name, input =
      match arg with
      | Document d when List.mem_assoc "field" d ->
        let part = named [ "field"; "input" ] in
        (need part "field", match part "input" with Some e -> build e | None -> fun env -> env.root)
      | v -> (v, fun env -> env.root)
    in
    let name = match name with String s when Bson.is_operator_key s -> refuse 5654600 "$getField requires 'field' to evaluate to a constant" | v -> build v in
    fun env ->
      let k = string op (name env) in
      (match input env with Document d -> Option.value ~default:missing (Bson.field k d) | v when nothing v -> v | _ -> missing)
  | "$setField" | "$unsetField" ->
    let part = named [ "field"; "input"; "value" ] in
    let name = build (need part "field") and input = build (need part "input") in
    let value = if op = "$setField" then build (need part "value") else fun _ -> missing in
    fun env ->
      (match input env with
       | v when nothing v -> Null
       | Document d -> Document (set_field (string op (name env)) (value env) d)
       | v -> refuse 4161105 "%s requires 'input' to evaluate to type Object, not %s" op (kind v))
  | "$allElementsTrue" -> unary (fun v -> bool (List.for_all truthy (list op v)))
  | "$anyElementTrue" -> unary (fun v -> bool (List.exists truthy (list op v)))
  | "$setUnion" ->
    let l = all () in
    fun env ->
      let l = List.map (fun e -> e env) l in
      if List.exists nothing l then Null else Array (List.sort_uniq Bson.compare (List.concat_map (list op) l))
  | "$setIntersection" ->
    let l = all () in
    fun env ->
      let l = List.map (fun e -> e env) l in
      if List.exists nothing l then Null
      else (
        match List.map (list op) l with
        | [] -> Array []
        | first :: rest ->
          let rest = List.map table rest in
          Array (List.sort_uniq Bson.compare (List.filter (fun v -> List.for_all (fun t -> Set.mem t v) rest) first)))
  | "$setDifference" ->
    sets (fun a b ->
        let seen = table b in
        Array (List.filter (fun v -> (not (Set.mem seen v)) && (Set.replace seen v (); true)) a))
  | "$setEquals" ->
    let l = all () in
    if List.length l < 2 then refuse 17045 "$setEquals needs at least two arguments had: %d" (List.length l);
    fun env ->
      let l = List.map (fun e -> List.sort_uniq Bson.compare (list op (e env))) l in
      bool (List.for_all (fun s -> List.compare Bson.compare (List.hd l) s = 0) l)
  | "$setIsSubset" -> binary (fun a b -> let b = table (list op b) in bool (List.for_all (Set.mem b) (list op a)))
  (* the accumulators, over an array or the arguments *)
  | "$sum" -> folding Fold.sum
  | "$avg" -> folding Fold.average
  | "$min" -> folding Fold.min
  | "$max" -> folding Fold.max
  | "$stdDevPop" -> folding (Fold.deviation ~sample:false)
  | "$stdDevSamp" -> folding (Fold.deviation ~sample:true)
  | "$firstN" -> n_of Fold.first_n
  | "$lastN" -> n_of Fold.last_n
  | "$minN" -> n_of Fold.min_n
  | "$maxN" -> n_of Fold.max_n
  | "$median" | "$percentile" ->
    let part = named [ "input"; "p"; "method" ] in
    let input = build (need part "input") in
    let fold = percentile op part in
    fun env -> gather (fold ()) (match input env with Array l -> l | v -> [ v ])
  (* types *)
  | "$type" -> unary (fun v -> str (kind v))
  | "$isNumber" -> unary (fun v -> bool (v != missing && Num.is_number v))
  | "$toString" -> to_type "string"
  | "$toInt" -> to_type "int"
  | "$toLong" -> to_type "long"
  | "$toDouble" -> to_type "double"
  | "$toDecimal" -> to_type "decimal"
  | "$toBool" -> to_type "bool"
  | "$toDate" -> to_type "date"
  | "$toObjectId" -> to_type "objectId"
  | "$convert" ->
    let part = named [ "input"; "to"; "onError"; "onNull"; "format"; "subtype"; "byteOrder" ] in
    let input = build (need part "input") and target = build (need part "to") in
    let on_error = Option.map build (part "onError") and on_null = Option.map build (part "onNull") in
    fun env ->
      let v = input env in
      if nothing v then match on_null with Some e -> e env | None -> Null
      else (
        match (match target env with Document _ as d -> Option.value ~default:Bson.Null (Bson.get d "type") | v -> v) with
        | t when nothing t -> Null
        | t -> (
          let name = match t with String s -> s | t -> ( match Schema.type_codes t with [ c ] -> List.assoc c [ (1, "double"); (2, "string"); (7, "objectId"); (8, "bool"); (9, "date"); (16, "int"); (18, "long"); (19, "decimal"); (3, "object"); (4, "array"); (5, "binData") ] | _ -> "" | exception Not_found -> "") in
          try convert name v with Refused (241, _) when on_error <> None -> (Option.get on_error) env))
  | "$binarySize" -> unary_null (function String s -> Int (String.length s) | Binary { data; _ } -> Int (String.length data) | v -> refuse 51276 "$binarySize requires a string or BinData argument, found: %s" (kind v))
  | "$bsonSize" -> unary_null (function Document _ as d -> Int (bson_size d) | v -> refuse 31393 "$bsonSize requires a document input, found: %s" (kind v))
  (* dates *)
  | "$year" -> part (fun p -> p.year)
  | "$month" -> part (fun p -> p.month)
  | "$dayOfMonth" -> part (fun p -> p.day)
  | "$hour" -> part (fun p -> p.hour)
  | "$minute" -> part (fun p -> p.minute)
  | "$second" -> part (fun p -> p.second)
  | "$millisecond" -> part (fun p -> p.millisecond)
  | "$dayOfWeek" -> date_part (fun z ms -> Int (Calendar.day_of_week z ms))
  | "$dayOfYear" -> date_part (fun z ms -> Int (Calendar.day_of_year z ms))
  | "$week" -> date_part (fun z ms -> Int (Calendar.week z ms))
  | "$isoWeek" -> date_part (fun z ms -> Int (fst (Calendar.iso_week z ms)))
  | "$isoWeekYear" -> date_part (fun z ms -> Int64 (Int64.of_int (snd (Calendar.iso_week z ms))))
  | "$isoDayOfWeek" -> date_part (fun z ms -> Int (((Calendar.day_of_week z ms + 5) mod 7) + 1))
  | "$dateToParts" ->
    let part = named [ "date"; "timezone"; "iso8601" ] in
    let when_ = build (need part "date") and zone = zone (part "timezone") and iso = optional part "iso8601" in
    fun env ->
      (match (when_ env, zone env) with
       | v, Some z when not (nothing v) ->
         let ms = date op v in
         let p = Calendar.parts z ms in
         let i n = Bson.Int n in
         let time = [ ("hour", i p.hour); ("minute", i p.minute); ("second", i p.second); ("millisecond", i p.millisecond) ] in
         if truthy (iso env) then
           let week, year = Calendar.iso_week z ms in
           Document ([ ("isoWeekYear", i year); ("isoWeek", i week); ("isoDayOfWeek", i (((Calendar.day_of_week z ms + 5) mod 7) + 1)) ] @ time)
         else Document ([ ("year", i p.year); ("month", i p.month); ("day", i p.day) ] @ time)
       | _ -> Null)
  | "$dateFromParts" ->
    let part = named [ "year"; "month"; "day"; "isoWeekYear"; "isoWeek"; "isoDayOfWeek"; "hour"; "minute"; "second"; "millisecond"; "timezone" ] in
    let get key default = match part key with None -> fun _ -> Some default | Some e -> let e = build e in fun env -> ( match e env with v when nothing v -> None | v -> Some (whole op v)) in
    let iso = part "isoWeekYear" <> None in
    if (not iso) && part "year" = None then refuse 40516 "$dateFromParts requires either 'year' or 'isoWeekYear' to be present";
    let a = get (if iso then "isoWeekYear" else "year") 1 and b = get (if iso then "isoWeek" else "month") 1 and c = get (if iso then "isoDayOfWeek" else "day") 1 in
    let h = get "hour" 0 and m = get "minute" 0 and s = get "second" 0 and l = get "millisecond" 0 and zone = zone (part "timezone") in
    fun env ->
      (match (a env, b env, c env, (h env, m env, s env, l env), zone env) with
       | Some year, Some b, Some c, (Some hour, Some minute, Some second, Some millisecond), Some z ->
         let month, day =
           if iso then
             (* the week with 4 January in it is the first *)
             let fourth = Calendar.of_parts Calendar.utc { year; month = 1; day = 4; hour = 0; minute = 0; second = 0; millisecond = 0 } in
             (1, 4 - ((Calendar.day_of_week Calendar.utc fourth + 5) mod 7) + (7 * (b - 1)) + c - 1)
           else (b, c)
         in
         Date (Calendar.of_parts z { year; month; day; hour; minute; second; millisecond })
       | _ -> Null)
  | "$dateToString" ->
    let part = named [ "date"; "format"; "timezone"; "onNull" ] in
    let when_ = build (need part "date") and format = Option.map build (part "format") and on_null = Option.map build (part "onNull") in
    let zoned = part "timezone" and zone = zone (part "timezone") in
    let default = if zoned = None then "%Y-%m-%dT%H:%M:%S.%LZ" else "%Y-%m-%dT%H:%M:%S.%L" in
    fun env ->
      (match (when_ env, zone env, match format with None -> str default | Some e -> e env) with
       | v, _, _ when nothing v -> ( match on_null with Some e -> e env | None -> Null)
       | v, Some z, f when not (nothing f) -> str (Calendar.format z (string op f) (date op v))
       | _ -> Null)
  | "$dateFromString" ->
    let part = named [ "dateString"; "format"; "timezone"; "onNull"; "onError" ] in
    let s = build (need part "dateString") and format = optional part "format" and zone = zone (part "timezone") in
    let on_null = Option.map build (part "onNull") and on_error = Option.map build (part "onError") in
    fun env ->
      (match (s env, zone env) with
       | v, _ when nothing v -> ( match on_null with Some e -> e env | None -> Null)
       | _, None -> Null
       | v, Some z -> (
         let format = match format env with f when nothing f -> None | f -> Some (string op f) in
         match (match v with String s -> Calendar.read ?format z s | _ -> None) with
         | Some ms -> Date ms
         | None -> ( match on_error with Some e -> e env | None -> refuse 241 "Error parsing date string '%s'" (Bson.to_string v))))
  | "$dateAdd" -> date_add 1L
  | "$dateSubtract" -> date_add (-1L)
  | "$dateDiff" ->
    let part = named [ "startDate"; "endDate"; "unit"; "timezone"; "startOfWeek" ] in
    let a = build (need part "startDate") and b = build (need part "endDate") and unit_ = unit_of part and zone = zone (part "timezone") and week_start = week_start part in
    fun env ->
      (match (a env, b env, unit_ env, zone env) with
       | a, b, Some u, Some z when not (nothing a || nothing b) -> Int64 (Calendar.diff z u ~week_start:(week_start env) (date op a) (date op b))
       | _ -> Null)
  | "$dateTrunc" ->
    let part = named [ "date"; "unit"; "binSize"; "timezone"; "startOfWeek" ] in
    let d = build (need part "date") and unit_ = unit_of part and zone = zone (part "timezone") and week_start = week_start part in
    let bin = match part "binSize" with None -> fun _ -> Bson.Int 1 | Some e -> build e in
    fun env ->
      (match (d env, unit_ env, bin env, zone env) with
       | d, Some u, bin, Some z when not (nothing d || nothing bin) ->
         let bin = whole op bin in
         if bin < 1 then refuse 5439017 "$dateTrunc requires 'binSize' to be greater than 0";
         Date (Calendar.trunc z u ~bin ~week_start:(week_start env) (date op d))
       | _ -> Null)
  | "$tsSecond" -> unary_null (function Timestamp { t; _ } -> Int64 (Int64.of_int t) | v -> refuse 5687301 "Argument to $tsSecond must be a timestamp, but is %s" (kind v))
  | "$tsIncrement" -> unary_null (function Timestamp { i; _ } -> Int64 (Int64.of_int i) | v -> refuse 5687302 "Argument to $tsIncrement must be a timestamp, but is %s" (kind v))
  | "$function" | "$accumulator" -> refuse 31264 "%s runs JavaScript, which is not supported" op
  | _ -> refuse 31325 "Unknown expression %s" op

and build_with scope names e = build { scope with names = names @ scope.names } e

and name_of part key =
  match part key with
  | None -> "this"
  | Some (Bson.String s) when s <> "" && not (Bson.is_operator_key s) -> s
  | Some _ -> refuse 16866 "'%s' must be the name of a variable" key

and percentile op part =
  match part "method" with
  | Some (Bson.String ("approximate" | "discrete" | "continuous")) -> (
    match (op, part "p") with
    | "$median", None -> Fold.percentiles [ 0.5 ] List.hd
    | "$percentile", Some (Bson.Array (_ :: _ as l)) ->
      let p v = match Bson.as_float v with Some f when f >= 0. && f <= 1. -> f | _ -> refuse 7750303 "'p' must be numbers from 0 to 1" in
      Fold.percentiles (List.map p l) (fun l -> Bson.Array l)
    | _ -> refuse 7750301 "'p' must be a non-empty array of numbers")
  | _ -> refuse 7750302 "'method' must be 'approximate'"

(* It is enough to look at the text of an expression: what is no path is a constant, or the name of something. *)
let fields e =
  let exception Whole in
  let add name found = let top = Path.top name in if List.mem top found then found else top :: found in
  let rec go found (e : Bson.t) =
    match e with
    | String s when String.starts_with ~prefix:"$$ROOT" s || String.starts_with ~prefix:"$$CURRENT" s -> raise Whole
    | String s when Bson.is_operator_key s && not (String.starts_with ~prefix:"$$" s) -> add (String.sub s 1 (String.length s - 1)) found
    | Array l -> List.fold_left go found l
    | Document d ->
      List.fold_left
        (fun found (name, e) ->
          match (name, e) with
          | "$literal", _ -> found
          | "$getField", _ -> raise Whole
          | "sortBy", Bson.Document order -> List.fold_left (fun found (name, _) -> add name found) found order
          | _ -> go found e)
        found d
    | _ -> found
  in
  match go [] e with found -> Some found | exception Whole -> None

let compile ?(vars = []) e = build { vars; names = [] } e
let run e root = e { root; locals = [] }
