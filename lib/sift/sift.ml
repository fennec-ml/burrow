include Shape
include Rules

let decode = Reader.decode

let%fixture takes re =
  let codec = pattern re string in
  fun s -> Result.is_ok (decode codec (Bson.str s))

(* burrow's own $regex, which knows far more *)
let%fixture database re =
  let c = Minimongo.create () in
  fun s ->
    ignore (Minimongo.insert c (Bson.doc [ ("_id", Bson.str "a"); ("s", Bson.str s) ]));
    let found = Memory.count c (Bson.doc [ ("s", Bson.doc [ ("$regex", Bson.str re) ]) ]) = 1 in
    ignore (Memory.remove c (Bson.doc []));
    found

let%fixture of_numbers parts numbers = String.concat "" (List.map (fun n -> parts.((n land max_int) mod Array.length parts)) numbers)

let%fixture steps =
  [| "a"; "b"; "."; "[ab]"; "[^a]"; "[a-c]"; "ü"; "[ä-ü]"; "\\."; "\\d"; "\\w"; "a+"; "b*"; "c?"; "[ab]+"; ".*"; "\\d+"; "a{2}"; "b{1,}"; "[a-c]{0,2}"; "[\\w-]"; "-" |]

let%fixture letters = [| "a"; "b"; "c"; "."; "ü"; "ä"; "1"; "2"; "-"; "_"; "🦊"; " "; "\n"; "aa"; "bb" |]

let%prop "a pattern takes what $regex takes, wherever it begins and ends [budget 800ms: patterns and texts by chance, against $regex]" = fun (from_start : bool) (to_end : bool) (pattern : int list) (texts : int list list) ->
  let re = (if from_start then "^" else "") ^ of_numbers steps pattern ^ if to_end then "$" else "" in
  let takes = takes re and database = database re in
  (* in the database [$] is also before a newline at the very end *)
  List.for_all (fun text -> let s = of_numbers letters text in String.ends_with ~suffix:"\n" s || takes s = database s) ([] :: texts)

let%test "one with more steps than a number has bits" =
  let re = "^" ^ String.concat "" (List.init 70 (fun i -> if i mod 3 = 0 then "a?" else "a")) ^ "$" in
  let takes = takes re in
  List.for_all (fun n -> takes (String.make n 'a') = (n >= 46 && n <= 70)) [ 0; 29; 30; 31; 45; 46; 47; 59; 60; 61; 69; 70; 71; 90 ]
  && not (takes (String.make 50 'a' ^ "b"))

let%test "no text makes it slow: each letter is looked at once" =
  let takes = takes "^a*a*a*a*a*a*a*a*b$" and long = String.make 200_000 'a' in
  let began = Sys.time () in
  (not (takes long)) && takes (long ^ "b") && Sys.time () -. began < 2.

let%fixture ok = function Ok _ -> true | Error _ -> false

let%test "refinements stack and COLLECT all violations with messages" =
  let c = min_len 3 (max_len 5 (slug string)) in
  (match decode c (Bson.str "ab") with
  | Error [ e ] -> e.msg = "must be at least 3 characters"
  | _ -> false)
  && ok (decode c (Bson.str "abc-1"))
  && (match decode c (Bson.str "A!") with
     | Error es -> List.length es = 2 (* too short AND not a slug — both collected *)
     | Ok _ -> false)

let%fixture err_of_sift = function Error _ -> true | Ok _ -> false

let%test "list refinements + element errors carry the index" =
  let c = max_items 2 (unique_items (list (non_empty string))) in
  err_of_sift (decode c (Bson.array [ Bson.str "a"; Bson.str "a" ]))
  && err_of_sift (decode c (Bson.array [ Bson.str "a"; Bson.str "b"; Bson.str "c" ]))
  && (match decode (list (non_empty string)) (Bson.array [ Bson.str "x"; Bson.str "" ]) with
     | Error [ e ] -> e.path = [ "1" ]
     | _ -> false)

let%test "pattern: the portable subset (anchors, classes, quantifiers); email/slug presets" =
  let zip = pattern "^[0-9][0-9][0-9][0-9][0-9]$" string in
  ok (decode zip (Bson.str "12345"))
  && err_of_sift (decode zip (Bson.str "1234x"))
  && ok (decode (email string) (Bson.str "a.b+c@ex-ample.org"))
  && err_of_sift (decode (email string) (Bson.str "not-an-email"))
  (* email/url carry a HUMAN message, not the raw regex (a form field's error is user-facing) *)
  && (match decode (email string) (Bson.str "not-an-email") with
     | Error [ e ] -> e.msg = "must be a valid email address"
     | _ -> false)
  && (match decode (url string) (Bson.str "nope") with
     | Error [ e ] -> e.msg = "must be a valid URL"
     | _ -> false)
  && ok (decode (slug string) (Bson.str "my-page-2"))
  && err_of_sift (decode (slug string) (Bson.str "My Page"))

let%test "opt_list tolerates absence; dft fills; str_map checks each value with its key in the path" =
  let c =
    (
      seal
        (record (fun tags n i18n -> (tags, n, i18n))
        |> field (opt_list "tags" string) (fun (t, _, _) -> t)
        |> field (dft "n" int 7) (fun (_, n, _) -> n)
        |> field (req "i18n" (str_map (non_empty string))) (fun (_, _, m) -> m)))
  in
  (match decode c (Bson.doc [ ("i18n", Bson.doc [ ("de", Bson.str "Hallo") ]) ]) with
  | Ok ([], 7, [ ("de", "Hallo") ]) -> true
  | _ -> false)
  && (match decode c (Bson.doc [ ("i18n", Bson.doc [ ("fr", Bson.str "") ]) ]) with
     | Error [ e ] -> e.path = [ "i18n"; "fr" ]
     | _ -> false)

let%test "a missing required field has code \"required\"; a type mismatch has code \"type\"" =
  let c = seal (record (fun a -> a) |> field (req "n" int) (fun v -> v)) in
  (match decode c (Bson.doc []) with Error [ e ] -> e.code = "required" | _ -> false)
  && match decode c (Bson.doc [ ("n", Bson.str "x") ]) with Error [ e ] -> e.code = "type" | _ -> false

let%test "from_string: native OR stringly number, then the inner checks run" =
  let c = from_string (min_i 1 int) in
  (match decode c (Bson.int 5) with Ok 5 -> true | _ -> false)
  && (match decode c (Bson.str "5") with Ok 5 -> true | _ -> false)
  && err_of_sift (decode c (Bson.str "0")) (* parsed to 0, then min_i 1 rejects *)
  && err_of_sift (decode c (Bson.str "abc")) (* unparseable → type error *)

let%test "from_string: bool/float coercions" =
  (match decode (from_string bool) (Bson.str "true") with Ok true -> true | _ -> false) && (match decode (from_string float) (Bson.str "2.5") with Ok 2.5 -> true | _ -> false)

let%fixture noted () =
  (
    fields
      [ member (req "s" string) (fun (s, _, _) -> s); member (req "n" (min_i 1 int)) (fun (_, n, _) -> n); member (opt "note" string) (fun (_, _, note) -> note) ]
      (fun from ->
        let s = pull from (req "s" string) in
        let n = pull from (req "n" (min_i 1 int)) in
        (s, n, pull from (opt "note" string))))

(* [size] must agree with the real encoder *)
let%test "lengths count characters, not bytes: the form, the server and $jsonSchema agree" =
  let c = min_len 2 (max_len 4 string) in
  ok (decode c (Bson.str "Über")) (* 4 characters, 5 bytes *)
  && ok (decode c (Bson.str "ñö"))
  && err_of_sift (decode c (Bson.str "Übers"))
  && err_of_sift (decode c (Bson.str "ü"))
  && ok (decode (max_len 1 string) (Bson.str "🦊")) (* one code point, four bytes *)

let%test "every refinement says it in the app's words when given ?msg" =
  let said c v m = match decode c v with Error [ e ] -> e.msg = m | _ -> false in
  said (multiple_of ~msg:"Whole cents only" 0.01 float) (Bson.float 0.005) "Whole cents only"
  && said (unique_items ~msg:"Each tag once" (list string)) (Bson.Array [ Bson.str "a"; Bson.str "a" ]) "Each tag once"
  && said (max_len ~msg:"Keep it short" 2 string) (Bson.str "abc") "Keep it short"

let%test "the fields of a document stand in any order, and there may be others between them" =
  let shuffled = Bson.doc [ ("note", Bson.str "hi"); ("x", Bson.Null); ("n", Bson.int 5); ("y", Bson.int 1); ("s", Bson.str "a") ] in
  decode (noted ()) shuffled = Ok ("a", 5, Some "hi") && decode (noted ()) (Bson.doc [ ("n", Bson.int 5); ("s", Bson.str "a") ]) = Ok ("a", 5, None)

let%test "of a name that stands there twice the first one counts, as in the database" =
  decode (noted ()) (Bson.doc [ ("s", Bson.str "a"); ("s", Bson.str "b"); ("n", Bson.int 1); ("n", Bson.int 2) ]) = Ok ("a", 1, None)

let%test "a whole number is read in each of the three types of the database" =
  List.for_all (fun v -> decode int v = Ok 7) [ Bson.Int 7; Bson.Int64 7L; Bson.Float 7. ]
  && List.for_all (fun v -> err_of_sift (decode int v)) [ Bson.Float 7.5; Bson.Float nan; Bson.Float infinity; Bson.Float 1e300; Bson.str "7"; Bson.Null ]
  && decode float (Bson.Int 7) = Ok 7. && decode date (Bson.Int64 7L) = Ok 7L

let to_bson = Writer.write

let%test "option: absent and null decode None; None omits the key; checks apply to Some" =
  let c = seal (record (fun a -> a) |> field (opt "note" (min_len 2 string)) (fun x -> x)) in
  (match decode c (Bson.doc []) with Ok None -> true | _ -> false)
  && (match decode c (Bson.doc [ ("note", Bson.Null) ]) with Ok None -> true | _ -> false)
  && err_of_sift (decode c (Bson.doc [ ("note", Bson.str "x") ]))
  && (match to_bson c None with Bson.Document [] -> true | _ -> false)

let%test "id: accepts String and ObjectId; re-encodes oid-looking strings as ObjectId" =
  let oid = String.make 24 'a' in
  (match decode id (Bson.Object_id oid) with Ok s -> s = oid | _ -> false)
  && (match to_bson id oid with Bson.Object_id _ -> true | _ -> false)
  && (match to_bson id "plain" with Bson.String "plain" -> true | _ -> false)

let%test "map: round-trips through a transform both ways" =
  let c = map (fun s -> `Tag s) (function `Tag s -> s) string in
  (match decode c (Bson.str "x") with Ok (`Tag "x") -> true | _ -> false) && (match to_bson c (`Tag "y") with Bson.String "y" -> true | _ -> false)

let validate shape v = match Broken.value shape v with [] -> Ok () | errors -> Error errors

let%test "normalizers run before checks, both directions" =
  let c = non_empty (trim string) in
  (match decode c (Bson.str "  hi  ") with Ok "hi" -> true | _ -> false)
  && err_of_sift (decode c (Bson.str "   "))
  && (match validate c "   " with
     | Error [ e ] -> e.path = [] && e.msg = "must not be empty" && e.code = "min_len"
     | _ -> false)
  && (match to_bson (lowercase string) "AbC" with Bson.String "abc" -> true | _ -> false)

let%test "numeric refinements + float sanity (nan rejected by default, opt-out works)" =
  err_of_sift (decode float (Bson.Float Float.nan))
  && ok (decode float_nonfinite (Bson.Float Float.infinity))
  && err_of_sift (decode (min_i 1 int) (Bson.int 0))
  && ok (decode (multiple_of 0.5 float) (Bson.Float 2.5))
  && err_of_sift (decode (positive float) (Bson.Float 0.0))
  && err_of_sift (validate float Float.nan)

let encode_checked shape v = match Broken.value shape v with [] -> Ok (to_bson shape v) | errors -> Error errors

let%test "a rule of a whole case holds there and back" =
  let codec =
    (
      variant ~tag:"kind"
        [ case "span" (record (fun a b -> (a, b)) |> field (req "a" int) fst |> field (req "b" int) snd |> checking (fun (a, b) -> a <= b) "is the wrong way round")
            ~inj:Fun.id ~proj:Option.some ])
  in
  let said = function Error [ (e : error) ] -> e.msg = "is the wrong way round" | _ -> false in
  said (validate codec (2, 1)) && said (encode_checked codec (2, 1)) && ok (encode_checked codec (1, 2))
  && said (decode codec (Bson.doc [ ("kind", Bson.str "span"); ("a", Bson.int 2); ("b", Bson.int 1) ]))

let%test "a text is tidied before it is measured, in whichever order both are written" =
  let after = (max_len 2 (trim string)) and before = (trim (max_len 2 string)) in
  List.for_all (fun c -> decode c (Bson.str "  ab  ") = Ok "ab" && encode_checked c "  ab  " = Ok (Bson.str "ab") && ok (validate c "  ab  ")) [ after; before ]

let encode_json = Text.of_value
let json_of_bson = Text.of_bson
let decode_json shape s = match Text.read s with Ok b -> decode shape b | Error why -> Error [ err ~code:"json" [] why ]

let%fixture bag_c () =
  (
    seal
      (record (fun s n f b d i -> (s, n, f, b, d, i))
      |> field (req "s" string) (fun (s, _, _, _, _, _) -> s)
      |> field (req "n" int) (fun (_, n, _, _, _, _) -> n)
      |> field (req "f" float) (fun (_, _, f, _, _, _) -> f)
      |> field (req "b" bool) (fun (_, _, _, b, _, _) -> b)
      |> field (req "d" date) (fun (_, _, _, _, d, _) -> d)
      |> field (req "i" id) (fun (_, _, _, _, _, i) -> i)))

let%test "a text is UTF-8: U+FFFD stands for other bytes on the way out, and on the way in they are refused" =
  let refused s = match decode_json string s with Error [ e ] -> e.code = "json" | _ -> false in
  encode_json string "Gr\xc3\xbc\xc3\x9fe\n" = "\"Grüße\\n\""
  && encode_json string "a\xffb" = "\"a\u{FFFD}b\""
  && decode_json string "\"Gr\xc3\xbc\xc3\x9fe\"" = Ok "Grüße"
  && refused "\"a\xffb\"" && refused {|"\udc00"|} && refused {|"\ud83e"|}

let%test "decode_json parses relaxed JSON (numbers/escapes/unicode/nesting), validates, rejects junk" =
  (match decode_json (bag_c ()) {|{"s":"a\nb","n":42,"f":3.5,"b":true,"d":1700000000000,"i":"507f1f77bcf86cd799439011"}|} with
   | Ok ("a\nb", 42, 3.5, true, 1700000000000L, "507f1f77bcf86cd799439011") -> true
   | _ -> false)
  && (match decode_json string {|"café"|} with Ok "café" -> true | _ -> false) (* \u + UTF-8 *)
  && (match decode_json (list int) "[1, 2, 3]" with Ok [ 1; 2; 3 ] -> true | _ -> false)
  && (match decode_json (noted ()) {|{"s":"x","n":0}|} with Error _ -> true | _ -> false) (* n < min_i 1 *)
  && (match decode_json (bag_c ()) "not json" with Error [ e ] -> e.code = "json" | _ -> false)
  && (match decode_json int "42 oops" with Error [ e ] -> e.code = "json" | _ -> false) (* trailing data *)
  && (match decode_json (list int) "[1, 2" with Error _ -> true | _ -> false) (* unterminated *)

let equal = Derived.equal

let%fixture bson_c () = seal (record (fun v -> v) |> field (req "v" bson) (fun v -> v))

let%test "bson: the dynamic escape round-trips an arbitrary rich Bson.t value" =
  let v = Bson.doc [ ("a", Bson.array [ Bson.int 1; Bson.Float 2.5; Bson.bool true ]); ("o", Bson.oid "507f1f77bcf86cd799439011"); ("d", Bson.date 99L); ("big", Bson.Int64 9000000000L) ] in
  (match decode (bson_c ()) (to_bson (bson_c ()) v) with Ok v' -> equal (bson_c ()) v v' | _ -> false)
  && (match decode (bson_c ()) (to_bson (bson_c ()) Bson.Null) with Ok Bson.Null -> true | _ -> false)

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

let%test "an error has a code and what belongs to it, for somebody who says it in another language" =
  match field_get (req "title" (max_len 5 string)) (Bson.doc [ ("title", Bson.str "way too long") ]) with
  | Error [ e ] -> e.code = "max_len" && e.params = [ ("n", "5") ] && e.path = [ "title" ]
  | _ -> false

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

let%test "from_string: encode stays native, reflects as the inner type" =
  (match to_bson (from_string int) 7 with Bson.Int 7 -> true | _ -> false) && view (from_string int) = V_int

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

let%test "what it does not know is told where it is written" =
  let told re = match (pattern re string) with _ -> "" | exception Invalid_argument why -> why in
  List.for_all (fun (re, part) -> Hunt_unit.contains (told re) part)
    [ ("(a|b)", "("); ("a|b", "|"); ("[ab", "a [ without its ]"); ("\\bden", "\\b"); ("a{", "a { without its }"); ("a{x}", "number of times"); ("*a", "*"); ("a\\", "a \\ at the end"); ("[a-\\d]", "a range") ]

type%fixture addr = { zip : string }

type%fixture person = { name : string; addr : addr; from_ : int64; till : int64 }

let%fixture addr_c () = seal (record (fun zip -> { zip }) |> field (req "zip" (pattern "^[0-9][0-9][0-9]$" string)) (fun a -> a.zip))

let%fixture person_c () =
  (
    seal
      (record (fun name addr from_ till -> { name; addr; from_; till })
      |> field (req "name" (min_len 2 string)) (fun p -> p.name)
      |> field (req "addr" (addr_c ())) (fun p -> p.addr)
      |> field (req "from" date) (fun p -> p.from_)
      |> field (req "till" date) (fun p -> p.till)
      |> checking (fun p -> p.from_ < p.till) "from must precede till"))

let%test "nested record errors carry the full path; cross-field checks run on decode AND validate" =
  let bad = Bson.doc [ ("name", Bson.str "Jo"); ("addr", Bson.doc [ ("zip", Bson.str "12x") ]); ("from", Bson.Date 9L); ("till", Bson.Date 3L) ] in
  (match decode (person_c ()) bad with
  | Error es ->
      List.exists (fun e -> e.path = [ "addr"; "zip" ]) es
      && List.exists (fun e -> e.msg = "from must precede till") es
  | Ok _ -> false)
  && err_of_sift (validate (person_c ()) { name = "Jo"; addr = { zip = "123" }; from_ = 9L; till = 3L })
  && ok (validate (person_c ()) { name = "Jo"; addr = { zip = "123" }; from_ = 1L; till = 9L })

let%test "encode_checked is the one-call write boundary" =
  (match encode_checked (person_c ()) { name = "J"; addr = { zip = "123" }; from_ = 1L; till = 9L } with
  | Error [ e ] -> e.path = [ "name" ]
  | _ -> false)
  &&
  match encode_checked (person_c ()) { name = "Jo"; addr = { zip = "123" }; from_ = 1L; till = 9L } with
  | Ok (Bson.Document kvs) -> List.mem_assoc "addr" kvs
  | _ -> false

type%fixture price = Fixed of float | Auction of float * float

let%fixture price_c () =
  (
    variant ~tag:"kind"
      [
        case "fixed"
          (record (fun a -> Fixed a) |> field (req "amount" (positive float)) (function Fixed a -> a | _ -> 0.))
          ~inj:Fun.id ~proj:(function Fixed _ as v -> Some v | _ -> None);
        case "auction"
          (record (fun f s -> Auction (f, s))
          |> field (req "floor" (positive float)) (function Auction (f, _) -> f | _ -> 0.)
          |> field (req "step" (min_f 0.5 float)) (function Auction (_, s) -> s | _ -> 0.))
          ~inj:Fun.id ~proj:(function Auction _ as v -> Some v | _ -> None);
      ])

let%test "variants: tag dispatch round-trips; unknown tags and bad payloads error; checks apply per case" =
  (match decode (price_c ()) (to_bson (price_c ()) (Auction (5.0, 1.0))) with Ok (Auction (5.0, 1.0)) -> true | _ -> false)
  && (match to_bson (price_c ()) (Fixed 2.0) with
     | Bson.Document (("kind", Bson.String "fixed") :: _) -> true
     | _ -> false)
  && err_of_sift (decode (price_c ()) (Bson.doc [ ("kind", Bson.str "rental") ]))
  && err_of_sift (decode (price_c ()) (Bson.doc [ ("kind", Bson.str "fixed"); ("amount", Bson.Float 0.0) ]))
  && err_of_sift (validate (price_c ()) (Fixed (-1.0)))

let%test "view: reflection exposes fields, requiredness, and hints for renderers" =
  match view (person_c ()) with
  | V_obj fields ->
      List.length fields = 4
      && (match List.find_opt (fun (n, _, _) -> n = "name") fields with
         | Some (_, true, V_check (H_min_len 2, V_string)) -> true
         | _ -> false)
      && (match List.find_opt (fun (n, _, _) -> n = "addr") fields with
         | Some (_, true, V_obj [ ("zip", true, V_check (H_pattern _, V_string)) ]) -> true
         | _ -> false)
  | _ -> false

let%test "view: variants reflect tag and per-case fields; opt fields reflect as not-required" =
  (match view (price_c ()) with
  | V_variant ("kind", [ ("fixed", [ ("amount", true, _) ]); ("auction", _) ]) -> true
  | _ -> false)
  &&
  let c = seal (record (fun a -> a) |> field (opt "x" string) (fun v -> v)) in
  match view c with V_obj [ ("x", false, V_option V_string) ] -> true | _ -> false

type%fixture tree = { v : string; kids : tree list }

let%fixture tree_codec () =
  (fix (fun tree -> seal (record (fun v kids -> { v; kids }) |> field (req "v" string) (fun t -> t.v) |> field (opt_list "kids" tree) (fun t -> t.kids))))

let%test "fix: a recursive tree round-trips at depth" =
  let t = { v = "root"; kids = [ { v = "a"; kids = [] }; { v = "b"; kids = [ { v = "b1"; kids = [] } ] } ] } in
  match decode (tree_codec ()) (to_bson (tree_codec ()) t) with Ok t' -> t' = t | Error _ -> false

let%test "fix: a nested decode error is still path-tagged" =
  ( match decode (tree_codec ()) (Bson.doc [ ("v", Bson.str "r"); ("kids", Bson.array [ Bson.doc [ ("v", Bson.int 5) ] ]) ]) with Error (e :: _) -> e.path <> [] | _ -> false)

let%fixture opt_c () = (seal (record (fun a b -> (a, b)) |> field (opt "a" string) fst |> field (opt_list "b" int) snd))
let%fixture list_c () = seal (record (fun xs -> xs) |> field (req "xs" (list (non_empty string))) (fun xs -> xs))
type%fixture figure = Circle of float | Rect of (float * float)

let%fixture figure_c () =
  (
    variant ~tag:"kind"
      [ case "circle" (record (fun r -> r) |> field (req "r" float) (fun r -> r)) ~inj:(fun r -> Circle r) ~proj:(function Circle r -> Some r | _ -> None);
        case "rect" (record (fun w h -> (w, h)) |> field (req "w" float) fst |> field (req "h" float) snd) ~inj:(fun (w, h) -> Rect (w, h)) ~proj:(function Rect (w, h) -> Some (w, h) | _ -> None) ])

let%test "equal — reflexive, distinguishes fields, variant cases" =
  let v = ("hi", 42, 3.5, true, 1L, "id") in
  equal (bag_c ()) v v
  && (not (equal (bag_c ()) v ("hi", 43, 3.5, true, 1L, "id")))
  && equal (opt_c ()) (None, []) (None, [])
  && (not (equal (opt_c ()) (Some "x", []) (None, [])))
  && equal (figure_c ()) (Circle 2.0) (Circle 2.0)
  && (not (equal (figure_c ()) (Circle 2.0) (Rect (2.0, 3.0))))
  && equal (list_c ()) [ "a"; "b" ] [ "a"; "b" ]
  && (not (equal (list_c ()) [ "a"; "b" ] [ "a"; "c" ]))
  && not (equal (list_c ()) [ "a" ] [ "a"; "b" ])

let%fixture range_c () = (seal (record (fun lo hi -> (lo, hi)) |> field (req "lo" int) fst |> field (req "hi" int) snd |> checking (fun (lo, hi) -> lo <= hi) "lo must be <= hi"))

let%test "compare — total order, consistent with equal, sorts correctly" =
  compare (bag_c ()) ("a", 1, 0., true, 0L, "x") ("a", 1, 0., true, 0L, "x") = 0
  && compare (bag_c ()) ("a", 1, 0., true, 0L, "x") ("a", 2, 0., true, 0L, "x") < 0
  && compare (figure_c ()) (Circle 1.0) (Rect (1., 1.)) < 0 (* Circle declared before Rect *)
  && (let sorted = List.sort (compare (range_c ())) [ (3, 9); (1, 2); (2, 5); (1, 1) ] in sorted = [ (1, 1); (1, 2); (2, 5); (3, 9) ])

let%fixture nested_c () =
  let author =
    (seal (record (fun n e -> (n, e)) |> field (req "name" (non_empty string)) fst |> field (req "email" (email string)) snd))
  in
  (seal (record (fun t a -> (t, a)) |> field (req "title" (max_len 5 string)) fst |> field (req "author" author) snd))

let%fixture coerce_c () = seal (record (fun n -> n) |> field (req "n" (from_string (min_i 1 int))) (fun n -> n))

let%test "default — sensible zeros; round-trips through encode/decode" =
  default (bag_c ()) = ("", 0, 0.0, false, 0L, "")
  && default (opt_c ()) = (None, [])
  && default (list_c ()) = []
  && (match default (figure_c ()) with Circle 0.0 -> true | _ -> false)
  && default (nested_c ()) = ("", ("", "")) (* nested record built from leaf defaults *)
  && default (coerce_c ()) = 0 (* structural zero — note 0 would fail this shape's [min_i 1] on validation *)
  && (match decode (bag_c ()) (to_bson (bag_c ()) (default (bag_c ()))) with Ok ("", 0, 0.0, false, 0L, "") -> true | _ -> false)

let%test "encode_json — relaxed (plain) JSON, round-trips, escapes, no extended wrapping" =
  let rt : 'a. 'a t -> 'a -> bool =
   fun c v -> match decode_json c (encode_json c v) with Ok v' -> equal c v v' | Error _ -> false
  in
  let contains hay sub =
    let hl = String.length hay and sl = String.length sub in
    let rec go i = i + sl <= hl && (String.sub hay i sl = sub || go (i + 1)) in
    go 0
  in
  rt (bag_c ()) ("hi\"x\\y", 42, 3.5, true, 1700000000000L, "507f1f77bcf86cd799439011")
  && rt (opt_c ()) (Some "x", [ 1; 2; 3 ])
  && rt (opt_c ()) (None, [])
  && rt (list_c ()) [ "a"; "b\nc"; "d" ] (* non-empty elements: list_c's element has non_empty *)
  && rt (figure_c ()) (Rect (3.0, 4.0))
  && rt (nested_c ()) ("ok", ("Ada", "ada@x.io"))
  && (let j = encode_json (bag_c ()) ("x", 42, 1.0, true, 0L, "abc") in contains j "42" && contains j "\"abc\"" && not (contains j "$number") && not (contains j "$oid"))

type%fixture status = Open | In_progress | Closed

let%fixture status_c () = enum [ ("open", Open); ("in_progress", In_progress); ("closed", Closed) ]

let%test "enum: names decode to their constructors and encode back" =
  (match decode (status_c ()) (Bson.str "in_progress") with Ok In_progress -> true | _ -> false)
  && (match to_bson (status_c ()) Closed with Bson.String "closed" -> true | _ -> false)
  && (match decode_json (list (status_c ())) {|["open","closed"]|} with Ok [ Open; Closed ] -> true | _ -> false)

let%test "enum: an unknown name is ONE error naming the allowed set, coded one_of" =
  match decode (status_c ()) (Bson.str "archived") with
  | Error [ e ] -> e.code = "one_of" && e.msg = "must be one of: open, in_progress, closed"
  | _ -> false

let%test "enum: inside a record, the field path and the derived equal/compare work" =
  let c = (record (fun title status -> (title, status)) |> field (req "title" string) fst |> field (req "status" (status_c ())) snd |> seal) in
  (match decode c (Bson.doc [ ("title", Bson.str "x"); ("status", Bson.str "nope") ]) with
   | Error [ e ] -> e.path = [ "status" ]
   | _ -> false)
  && equal (status_c ()) Open Open && not (equal (status_c ()) Open Closed)

let%fixture paths = function Ok _ -> [] | Error errors -> List.map (fun (e : error) -> (String.concat "." e.path, e.code)) errors

let%test "all that is wrong is told at once: what is missing, of another type, and against a rule" =
  let wrong = Bson.doc [ ("name", Bson.str "J"); ("addr", Bson.doc [ ("zip", Bson.int 5) ]); ("till", Bson.str "x") ] in
  Hunt_unit.check_eq "what is told"
    ~expected:[ ("name", "min_len"); ("addr.zip", "type"); ("from", "required"); ("till", "type") ]
    ~got:(paths (decode (person_c ()) wrong));
  paths (decode (noted ()) (Bson.doc [ ("s", Bson.int 1); ("n", Bson.int 0) ])) = [ ("s", "type"); ("n", "min") ]

(* what is read at once, and what is wrong, are found in two different ways *)
let%prop "what is refused always has a reason, and what is read has none against it" = fun (parts : (int * int) list) ->
  let names = [| "s"; "n"; "note"; "name"; "addr"; "from"; "till"; "kind"; "amount"; "floor"; "step"; "x" |] in
  let values =
    [| Bson.str "abc"; Bson.str ""; Bson.str "fixed"; Bson.str "auction"; Bson.Int 0; Bson.Int 7; Bson.Int64 7L; Bson.Float 2.; Bson.Float 0.5; Bson.Float nan; Bson.Null; Bson.Date 5L; Bson.Array [ Bson.str "a" ];
       Bson.doc [ ("zip", Bson.str "123") ]; Bson.doc [ ("zip", Bson.str "12") ]; Bson.doc [] |]
  in
  let pick from n = from.((n land max_int) mod Array.length from) in
  let document = Bson.doc (List.map (fun (name, value) -> (pick names name, pick values value)) parts) in
  let agrees codec = match decode codec document with Error errors -> errors <> [] | Ok v -> validate codec v = Ok () in
  agrees (noted ()) && agrees (person_c ()) && agrees (price_c ())
