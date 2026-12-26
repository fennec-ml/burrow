(* 2^31 and up is an int64 to everyone else, whatever OCaml's int holds *)
let is_int32 n = n >= -0x40000000 * 2 && n <= 0x3fffffff + 0x40000000

type t =
  | Null
  | Bool of bool
  | Int of int
  | Int64 of int64
  | Float of float
  | String of string
  | Document of (string * t) list
  | Array of t list
  | Object_id of string (* 24-char hex *)
  | Date of int64 (* milliseconds since the Unix epoch *)
  | Timestamp of { t : int; i : int } (* BSON timestamp: seconds + ordinal *)
  | Binary of { subtype : int; data : string }
  | Regex of { pattern : string; options : string }
  | Decimal128 of string
  | Code of string (* JavaScript code without scope *)
  | Code_with_scope of string * (string * t) list
  | Symbol of string
  | Min_key
  | Max_key

(* ---- construction helpers ------------------------------------------------ *)

let doc fields = Document fields
let str s = String s
let int n = Int n
let int64 n = Int64 n
let float f = Float f
let bool b = Bool b
let array xs = Array xs
let null = Null
let date ms = Date ms
let time seconds = Date (Int64.of_float (Float.round (seconds *. 1000.)))
let oid s = Object_id (String.lowercase_ascii s)

let is_hex_char c =
  (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

let object_id_of_string s =
  if String.length s = 24 && String.for_all is_hex_char s then Some (oid s) else None

let%test "object_id_of_string validates 24 hex" =
  object_id_of_string (String.make 24 'a') = Some (Object_id (String.make 24 'a'))
  && object_id_of_string "too-short" = None
  && object_id_of_string (String.make 24 'z') = None

(* a top-level field key that names a Mongo operator ($-prefixed) *)
let is_operator_key k = String.length k > 0 && k.[0] = '$'

(* ---- access -------------------------------------------------------------- *)

let fields = function Document kvs -> kvs | _ -> []

let%test "fields returns the field list" = fields (doc [ ("a", int 1) ]) = [ ("a", Int 1) ]

(* Most names differ in their first byte. An empty one has a byte there as well: the one that ends it. *)
let[@inline] same_name a b = a == b || (String.unsafe_get a 0 = String.unsafe_get b 0 && String.equal a b)

let rec field key = function
  | [] -> None
  | (k, v) :: rest -> if same_name k key then Some v else field key rest

let get t key = match t with Document kvs -> field key kvs | _ -> None

(* ── Bson: access + new DX ── *)
let%test "get reads a top-level field" = get (doc [ ("a", int 1) ]) "a" = Some (Int 1)

let%test "get of a missing field is None" = get (doc [ ("a", int 1) ]) "b" = None
let%test "get of a non-document is None" = get (str "x") "a" = None

let get_string t key = match get t key with Some (String s) -> Some s | _ -> None
let get_bool t key = match get t key with Some (Bool b) -> Some b | _ -> None
let get_time t key = match get t key with Some (Date ms) -> Some (Int64.to_float ms /. 1000.) | _ -> None

let%test "a time is kept to the millisecond" =
  let at seconds = get_time (doc [ ("at", time seconds) ]) "at" in
  time 1766548800.1239 = Date 1766548800124L
  && List.for_all (fun ms -> let s = Int64.to_float ms /. 1000. in time s = Date ms && at s = Some s) [ 0L; -1L; 1766548800123L; 253402300799999L ]
  && get_time (doc [ ("at", int 5) ]) "at" = None

let get_list t key = match get t key with Some (Array xs) -> Some xs | _ -> None

let get_int t key =
  match get t key with
  | Some (Int n) -> Some n
  | Some (Int64 n) -> Some (Int64.to_int n)
  | _ -> None

let get_float t key =
  match get t key with
  | Some (Float f) -> Some f
  | Some (Int n) -> Some (float_of_int n)
  | Some (Int64 n) -> Some (Int64.to_float n)
  | _ -> None

let%test "typed accessors" =
  let r = doc [ ("s", str "x"); ("n", int 3); ("f", float 1.5); ("b", bool true); ("l", array [ int 1 ]) ] in
  get_string r "s" = Some "x"
  && get_int r "n" = Some 3
  && get_float r "f" = Some 1.5
  && get_bool r "b" = Some true
  && get_list r "l" = Some [ Int 1 ]

let as_float = function
  | Int n -> Some (float_of_int n)
  | Int64 n -> Some (Int64.to_float n)
  | Float f -> Some f
  | Decimal128 d -> Option.map Decimal.to_float (Decimal.of_string d)
  | _ -> None

let decimal = function
  | Decimal128 s -> Option.value ~default:Decimal.zero (Decimal.of_string s)
  | Int n -> Decimal.of_int64 (Int64.of_int n)
  | Int64 n -> Decimal.of_int64 n
  | Float f -> Decimal.of_float ~digits:34 f
  | _ -> Decimal.zero

(* ---- order --------------------------------------------------------------- *)

(* MongoDB's order of the types *)
let type_rank = function
  | Min_key -> 0
  | Null -> 1
  | Int _ | Int64 _ | Float _ | Decimal128 _ -> 2
  | String _ | Symbol _ -> 3
  | Document _ -> 4
  | Array _ -> 5
  | Binary _ -> 6
  | Object_id _ -> 7
  | Bool _ -> 8
  | Date _ -> 9
  | Timestamp _ -> 10
  | Regex _ -> 11
  | Code _ -> 12
  | Code_with_scope _ -> 13
  | Max_key -> 14

let two_63 = 9223372036854775808.

(* exact, where converting the integer would round it; NaN is below everything *)
let compare_int64_float n f =
  if Float.is_nan f || f < -.two_63 then 1
  else if f >= two_63 then -1
  else match Int64.compare n (Int64.of_float f) with 0 -> Float.compare 0. (f -. Float.trunc f) | c -> c

let compare_float (x : float) y = if x = y then 0 else Float.compare x y

let payload ~subtype data =
  if subtype <> 2 then data
  else begin
    let length = Bytes.create 4 in
    Bytes.set_int32_le length 0 (Int32.of_int (String.length data));
    Bytes.to_string length ^ data
  end

(* of 32 bits, which JavaScript has turned negative *)
let compare_unsigned a b = Int.compare (a + min_int) (b + min_int)

(* A value can have another one in it twice, and be in the next one twice itself. Such a one is small, and goes on for ever: whoever goes
   through one counts the steps, so that others can go on in between. *)
let step steps = incr steps; Pace.at !steps

let rec compare_in steps a b =
  match (a, b) with
  | Int x, Int y -> Int.compare x y
  | (String x | Symbol x), (String y | Symbol y) -> String.compare x y
  | Object_id x, Object_id y -> String.compare x y
  | Int64 x, Int64 y | Date x, Date y -> Int64.compare x y
  | Float x, Float y -> compare_float x y
  | Int x, Int64 y -> Int64.compare (Int64.of_int x) y
  | Int64 x, Int y -> Int64.compare x (Int64.of_int y)
  | Int x, Float y -> compare_int64_float (Int64.of_int x) y
  | Int64 x, Float y -> compare_int64_float x y
  | Float x, Int y -> -compare_int64_float (Int64.of_int y) x
  | Float x, Int64 y -> -compare_int64_float y x
  | Decimal128 _, Float y -> Decimal.compare_float (decimal a) y
  | Float x, Decimal128 _ -> -Decimal.compare_float (decimal b) x
  | Decimal128 _, (Int _ | Int64 _ | Decimal128 _) | (Int _ | Int64 _), Decimal128 _ -> Decimal.compare (decimal a) (decimal b)
  | Bool x, Bool y -> Bool.compare x y
  | Document x, Document y -> if x == y then 0 else compare_fields steps x y
  | Array x, Array y -> if x == y then 0 else compare_elements steps x y
  | Timestamp x, Timestamp y -> ( match compare_unsigned x.t y.t with 0 -> compare_unsigned x.i y.i | c -> c)
  | Binary { subtype; data }, Binary y -> (
    let data = payload ~subtype data and data' = payload ~subtype:y.subtype y.data in
    match Int.compare (String.length data) (String.length data') with
    | 0 -> ( match Int.compare subtype y.subtype with 0 -> String.compare data data' | c -> c)
    | c -> c)
  | Regex x, Regex y -> ( match String.compare x.pattern y.pattern with 0 -> String.compare x.options y.options | c -> c)
  | Code x, Code y -> String.compare x y
  | Code_with_scope (x, s), Code_with_scope (y, t) -> ( match String.compare x y with 0 -> compare_fields steps s t | c -> c)
  | _ -> Int.compare (type_rank a) (type_rank b)

(* field by field: the type of the value, then the name, then the value *)
and compare_fields steps a b =
  match (a, b) with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | (k, x) :: a, (l, y) :: b -> (
    step steps;
    match Int.compare (type_rank x) (type_rank y) with
    | 0 -> ( match String.compare k l with 0 -> ( match compare_in steps x y with 0 -> compare_fields steps a b | c -> c) | c -> c)
    | c -> c)

and compare_elements steps a b =
  match (a, b) with
  | [], [] -> 0
  | [], _ -> -1
  | _, [] -> 1
  | x :: a, y :: b -> step steps; ( match compare_in steps x y with 0 -> compare_elements steps a b | c -> c)

(* what has no parts takes no steps *)
let no_steps = ref 0
let steps_of = function Document _ | Array _ | Code_with_scope _ -> ref 0 | _ -> no_steps
let compare a b = compare_in (steps_of a) a b

let%test "compare orders by BSON type precedence (number before string)" =
  compare (int 1) (str "a") < 0 && compare (str "a") (int 1) > 0

(* The type, and behind it as much of the value as finds room: the first bytes of a string, or the upper bits of the number that is
   nearest. An [int] has 32 bits in JavaScript. *)
let room = Sys.int_size - 5

let prefix v =
  let number f =
    let bits = Int64.bits_of_float (f +. 0.) in
    if Float.is_nan f then 0 else Int64.(to_int (shift_right_logical (if bits < 0L then lognot bits else logxor bits min_int) (64 - room)))
  in
  let first_of s =
    let bytes = ref 0 in
    for i = 0 to (room / 8) - 1 do bytes := (!bytes lsl 8) lor if i < String.length s then Char.code (String.unsafe_get s i) else 0 done;
    !bytes
  in
  let part =
    match v with
    | Int n -> number (float_of_int n)
    | Date n | Int64 n -> number (Int64.to_float n)
    | Float f -> number f
    | Decimal128 _ -> number (Option.get (as_float v))
    | String s | Symbol s | Object_id s -> first_of s
    | Bool b -> Bool.to_int b
    | _ -> 0
  in
  (type_rank v lsl room) lor part

let equal a b =
  a == b
  ||
  match (a, b) with
  | Int x, Int y -> Int.equal x y
  | (String x | Symbol x), (String y | Symbol y) | Object_id x, Object_id y -> String.equal x y
  | _ -> compare a b = 0

(* ── Bson: equality & ordering ── *)
let%test "equal across numeric types" =
  equal (int 1) (float 1.0) && equal (int 1) (int64 1L)

let%test "document equality is order-sensitive" =
  not (equal (doc [ ("a", int 1); ("b", int 2) ]) (doc [ ("b", int 2); ("a", int 1) ]))

let%test "nan is one value, as an index needs it to be" = equal (float nan) (float nan)

let rec same a b =
  a == b
  ||
  match (a, b) with
  | String x, String y -> String.equal x y
  | Int x, Int y -> Int.equal x y
  | Document x, Document y -> List.equal (fun (k, v) (l, w) -> String.equal k l && same v w) x y
  | Array x, Array y -> List.equal same x y
  | Float x, Float y -> Int64.equal (Int64.bits_of_float x) (Int64.bits_of_float y) || (Float.is_nan x && Float.is_nan y)
  | (Int n, Int64 l | Int64 l, Int n) -> (not (is_int32 n)) && Int64.equal (Int64.of_int n) l
  | _ -> Stdlib.compare a b = 0

(* Four bytes at a time. A table looks at the lower bits, which multiplying never fills from above. *)
let hash_string s =
  let n = String.length s in
  let h = ref n in
  let mix x = h := (!h lxor x) * 0x2545F491 in
  for i = 0 to (n / 4) - 1 do mix (Int32.to_int (String.get_int32_le s (4 * i))) done;
  for i = n land lnot 3 to n - 1 do mix (Char.code (String.unsafe_get s i)) done;
  !h lxor (!h lsr 15) lxor (!h lsr 30)

let rec hash_in steps v =
  match v with
  | Int _ | Int64 _ | Float _ | Decimal128 _ -> (
    match as_float v with Some f -> Hashtbl.hash (if f = 0. then 0. else f) | None -> 2)
  | String s | Symbol s | Object_id s | Code s -> hash_string s
  | Document d | Code_with_scope (_, d) -> List.fold_left (fun h (k, v) -> step steps; (((h * 31) + String.length k) * 31) + hash_in steps v) 4 d
  | Array l -> List.fold_left (fun h v -> step steps; (h * 31) + hash_in steps v) 5 l
  | v -> Hashtbl.hash v

let hash v = hash_in (steps_of v) v

let%test "equal values have equal hashes" =
  let same (a, b) = equal a b && hash a = hash b in
  let within v = [ v; doc [ ("a", v) ]; array [ v ]; Code_with_scope ("f", [ ("a", v) ]) ] in
  List.for_all (fun (a, b) -> List.for_all same (List.combine (within a) (within b)))
    [ (int 1, Float 1.); (int 1, Decimal128 "1.0"); (Float 0., Float (-0.)); (Int64 5L, int 5); (Decimal128 "NaN", Float nan); (Symbol "a", String "a") ]

(* ---- showing them, which is not extended JSON ----------------------------- *)

(* the number of 17 digits that is above the nearest of 16, unless it has fewer: [None] if it is not read as [f] *)
let above f =
  let s = Bytes.of_string (Printf.sprintf "%.15e" f) in
  let last = Bytes.index s 'e' - 1 in
  Bytes.set s last (Char.chr (Char.code (Bytes.get s last) + 1));
  let s = Bytes.to_string s in
  if s.[last] <= '9' && float_of_string s = f then Some s else None

(* Up to 15 digits tell doubles apart, so the first number of places that says the same is the shortest way to write it. *)
let rec with_places places unit size =
  let digits = Float.round (size *. unit) in
  if digits >= 1e15 then None
  else if digits /. unit <> size then with_places (places + 1) (unit *. 10.) size
  else
    let digits = if digits < 1e9 then string_of_int (int_of_float digits) else Printf.sprintf "%.0f" digits in
    let digits = String.make (Int.max 0 (places + 1 - String.length digits)) '0' ^ digits in
    let point = String.length digits - places in
    Some (if places = 0 then digits else String.sub digits 0 point ^ "." ^ String.sub digits point places)

let float_to_string f =
  let size = Float.abs f in
  if Float.is_nan f then "NaN"
  else if size = infinity then if f > 0. then "Infinity" else "-Infinity"
  else
    let rec go digits =
      let s = Printf.sprintf "%.*g" digits f in
      if float_of_string s = f then s
      else if digits < 16 then go (digits + 1)
      else
        match above f with
        | Some s -> s
        | None -> if size < 1e16 then Printf.sprintf "%.17g" f else Printf.sprintf "%.16e" f
    in
    match if size < 1e-4 then None else with_places 0 1. size with
    | Some s -> if f < 0. then "-" ^ s else s
    | None -> go (if size < Float.min_float then 1 else if size >= 1e15 && size < 1e16 then 16 else 15)

(* no more of it than that, and no half of a letter *)
let beginning ~most s =
  let rec cut i = if i > 0 && Char.code s.[i] land 0xC0 = 0x80 then cut (i - 1) else i in
  if String.length s <= most then s else String.sub s 0 (cut most)

let text ~most v =
  let b = Buffer.create 64 in
  let add = Buffer.add_string b in
  let rec value = function
    | Null -> add "null"
    | Bool x -> add (string_of_bool x)
    | Int n -> add (string_of_int n)
    | Int64 n -> add (Int64.to_string n); add "L"
    | Float f -> add (float_to_string f)
    | String s ->
      add "\"";
      String.iter (fun c -> if c = '"' || c = '\\' then Buffer.add_char b '\\'; Buffer.add_char b c) (beginning ~most s);
      add "\""
    | Object_id s -> Printf.bprintf b "ObjectId('%s')" s
    | Date d -> Printf.bprintf b "Date(%Ld)" d
    | Timestamp { t; i } -> Printf.bprintf b "Timestamp(%d,%d)" t i
    | Binary { subtype; data } -> Printf.bprintf b "Binary(%d,%S)" subtype data
    | Regex { pattern; options } -> Printf.bprintf b "/%s/%s" pattern options
    | Decimal128 s | Symbol s -> add s
    | Code s -> Printf.bprintf b "Code(%s)" s
    | Code_with_scope (s, _) -> Printf.bprintf b "Code(%s, <scope>)" s
    | Min_key -> add "MinKey"
    | Max_key -> add "MaxKey"
    | Document d -> add "{"; List.iteri (fun i (k, v) -> part i (fun () -> add k; add ": "; value v)) d; add "}"
    | Array l -> add "["; List.iteri (fun i v -> part i (fun () -> value v)) l; add "]"
  and part i write = if Buffer.length b <= most then begin if i > 0 then add ", "; write () end in
  value v;
  if Buffer.length b > most then add "...";
  Buffer.contents b

let to_string v = text ~most:max_int v

let%test "to_string renders a document" = to_string (doc [ ("a", int 1) ]) = "{a: 1}"

let%test "with every digit of a number, and a quote in a text is one of it" =
  to_string (doc [ ("at", float 1766563300.25); ("said", str {|"yes" \ no|}) ]) = {|{at: 1766563300.25, said: "\"yes\" \\ no"}|}

let brief v = text ~most:10_000 v
