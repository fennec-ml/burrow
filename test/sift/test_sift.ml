open Burrow_sift
module B = Bson

let ok = function Ok _ -> true | Error _ -> false
let err = function Error _ -> true | Ok _ -> false

let%test "refinements stack and COLLECT all violations with messages" =
  let c = Sift.(min_len 3 (max_len 5 (slug string))) in
  (match Sift.decode c (B.str "ab") with
  | Error [ e ] -> e.Sift.msg = "must be at least 3 characters"
  | _ -> false)
  && ok (Sift.decode c (B.str "abc-1"))
  && (match Sift.decode c (B.str "A!") with
     | Error es -> List.length es = 2 (* too short AND not a slug — both collected *)
     | Ok _ -> false)

let%test "normalizers run before checks, both directions" =
  let c = Sift.(non_empty (trim string)) in
  (match Sift.decode c (B.str "  hi  ") with Ok "hi" -> true | _ -> false)
  && err (Sift.decode c (B.str "   "))
  && (match Sift.validate c "   " with
     | Error [ e ] -> e.Sift.path = [] && e.Sift.msg = "must not be empty" && e.Sift.code = "min_len"
     | _ -> false)
  && (match Sift.to_bson (Sift.lowercase Sift.string) "AbC" with B.String "abc" -> true | _ -> false)

let%test "numeric refinements + float sanity (nan rejected by default, opt-out works)" =
  err (Sift.decode Sift.float (B.Float Float.nan))
  && ok (Sift.decode Sift.float_nonfinite (B.Float Float.infinity))
  && err (Sift.decode Sift.(min_i 1 int) (B.int 0))
  && ok (Sift.decode Sift.(multiple_of 0.5 float) (B.Float 2.5))
  && err (Sift.decode Sift.(positive float) (B.Float 0.0))
  && err (Sift.validate Sift.float Float.nan)

let%test "list refinements + element errors carry the index" =
  let c = Sift.(max_items 2 (unique_items (list (non_empty string)))) in
  err (Sift.decode c (B.array [ B.str "a"; B.str "a" ]))
  && err (Sift.decode c (B.array [ B.str "a"; B.str "b"; B.str "c" ]))
  && (match Sift.decode (Sift.list (Sift.non_empty Sift.string)) (B.array [ B.str "x"; B.str "" ]) with
     | Error [ e ] -> e.Sift.path = [ "1" ]
     | _ -> false)

let%test "pattern: the portable subset (anchors, classes, quantifiers); email/slug presets" =
  let zip = Sift.(pattern "^[0-9][0-9][0-9][0-9][0-9]$" string) in
  ok (Sift.decode zip (B.str "12345"))
  && err (Sift.decode zip (B.str "1234x"))
  && ok (Sift.decode (Sift.email Sift.string) (B.str "a.b+c@ex-ample.org"))
  && err (Sift.decode (Sift.email Sift.string) (B.str "not-an-email"))
  (* email/url carry a HUMAN message, not the raw regex (a form field's error is user-facing) *)
  && (match Sift.decode (Sift.email Sift.string) (B.str "not-an-email") with
     | Error [ e ] -> e.Sift.msg = "must be a valid email address"
     | _ -> false)
  && (match Sift.decode (Sift.url Sift.string) (B.str "nope") with
     | Error [ e ] -> e.Sift.msg = "must be a valid URL"
     | _ -> false)
  && ok (Sift.decode (Sift.slug Sift.string) (B.str "my-page-2"))
  && err (Sift.decode (Sift.slug Sift.string) (B.str "My Page"))

let%test "option: absent and null decode None; None omits the key; checks apply to Some" =
  let c = Sift.(seal (record (fun a -> a) |> field (opt "note" (min_len 2 string)) (fun x -> x))) in
  (match Sift.decode c (B.doc []) with Ok None -> true | _ -> false)
  && (match Sift.decode c (B.doc [ ("note", B.Null) ]) with Ok None -> true | _ -> false)
  && err (Sift.decode c (B.doc [ ("note", B.str "x") ]))
  && (match Sift.to_bson c None with B.Document [] -> true | _ -> false)

let%test "opt_list tolerates absence; dft fills; str_map checks each value with its key in the path" =
  let c =
    Sift.(
      seal
        (record (fun tags n i18n -> (tags, n, i18n))
        |> field (opt_list "tags" string) (fun (t, _, _) -> t)
        |> field (dft "n" int 7) (fun (_, n, _) -> n)
        |> field (req "i18n" (str_map (non_empty string))) (fun (_, _, m) -> m)))
  in
  (match Sift.decode c (B.doc [ ("i18n", B.doc [ ("de", B.str "Hallo") ]) ]) with
  | Ok ([], 7, [ ("de", "Hallo") ]) -> true
  | _ -> false)
  && (match Sift.decode c (B.doc [ ("i18n", B.doc [ ("fr", B.str "") ]) ]) with
     | Error [ e ] -> e.Sift.path = [ "i18n"; "fr" ]
     | _ -> false)

let%test "id: accepts String and ObjectId; re-encodes oid-looking strings as ObjectId" =
  let oid = String.make 24 'a' in
  (match Sift.decode Sift.id (B.Object_id oid) with Ok s -> s = oid | _ -> false)
  && (match Sift.to_bson Sift.id oid with B.Object_id _ -> true | _ -> false)
  && (match Sift.to_bson Sift.id "plain" with B.String "plain" -> true | _ -> false)

type addr = { zip : string }
type person = { name : string; addr : addr; from_ : int64; till : int64 }

let addr_c = Sift.(seal (record (fun zip -> { zip }) |> field (req "zip" (pattern "^[0-9][0-9][0-9]$" string)) (fun a -> a.zip)))

let person_c =
  Sift.(
    seal
      (record (fun name addr from_ till -> { name; addr; from_; till })
      |> field (req "name" (min_len 2 string)) (fun p -> p.name)
      |> field (req "addr" addr_c) (fun p -> p.addr)
      |> field (req "from" date) (fun p -> p.from_)
      |> field (req "till" date) (fun p -> p.till)
      |> checking (fun p -> p.from_ < p.till) "from must precede till"))

let%test "nested record errors carry the full path; cross-field checks run on decode AND validate" =
  let bad = B.doc [ ("name", B.str "Jo"); ("addr", B.doc [ ("zip", B.str "12x") ]); ("from", B.Date 9L); ("till", B.Date 3L) ] in
  (match Sift.decode person_c bad with
  | Error es ->
      List.exists (fun e -> e.Sift.path = [ "addr"; "zip" ]) es
      && List.exists (fun e -> e.Sift.msg = "from must precede till") es
  | Ok _ -> false)
  && err (Sift.validate person_c { name = "Jo"; addr = { zip = "123" }; from_ = 9L; till = 3L })
  && ok (Sift.validate person_c { name = "Jo"; addr = { zip = "123" }; from_ = 1L; till = 9L })

let%test "encode_checked is the one-call write boundary" =
  (match Sift.encode_checked person_c { name = "J"; addr = { zip = "123" }; from_ = 1L; till = 9L } with
  | Error [ e ] -> e.Sift.path = [ "name" ]
  | _ -> false)
  &&
  match Sift.encode_checked person_c { name = "Jo"; addr = { zip = "123" }; from_ = 1L; till = 9L } with
  | Ok (B.Document kvs) -> List.mem_assoc "addr" kvs
  | _ -> false

type price = Fixed of float | Auction of float * float

let price_c =
  Sift.(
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
  (match Sift.decode price_c (Sift.to_bson price_c (Auction (5.0, 1.0))) with Ok (Auction (5.0, 1.0)) -> true | _ -> false)
  && (match Sift.to_bson price_c (Fixed 2.0) with
     | B.Document (("kind", B.String "fixed") :: _) -> true
     | _ -> false)
  && err (Sift.decode price_c (B.doc [ ("kind", B.str "rental") ]))
  && err (Sift.decode price_c (B.doc [ ("kind", B.str "fixed"); ("amount", B.Float 0.0) ]))
  && err (Sift.validate price_c (Fixed (-1.0)))

let%test "view: reflection exposes fields, requiredness, and hints for renderers" =
  match Sift.view person_c with
  | Sift.V_obj fields ->
      List.length fields = 4
      && (match List.find_opt (fun (n, _, _) -> n = "name") fields with
         | Some (_, true, Sift.V_check (Sift.H_min_len 2, Sift.V_string)) -> true
         | _ -> false)
      && (match List.find_opt (fun (n, _, _) -> n = "addr") fields with
         | Some (_, true, Sift.V_obj [ ("zip", true, Sift.V_check (Sift.H_pattern _, Sift.V_string)) ]) -> true
         | _ -> false)
  | _ -> false

let%test "view: variants reflect tag and per-case fields; opt fields reflect as not-required" =
  (match Sift.view price_c with
  | Sift.V_variant ("kind", [ ("fixed", [ ("amount", true, _) ]); ("auction", _) ]) -> true
  | _ -> false)
  &&
  let c = Sift.(seal (record (fun a -> a) |> field (opt "x" string) (fun v -> v))) in
  match Sift.view c with Sift.V_obj [ ("x", false, Sift.V_option Sift.V_string) ] -> true | _ -> false

let%test "an error has a code and what belongs to it, for somebody who says it in another language" =
  match Sift.field_get Sift.(req "title" (max_len 5 string)) (B.doc [ ("title", B.str "way too long") ]) with
  | Error [ e ] -> e.code = "max_len" && e.params = [ ("n", "5") ] && e.path = [ "title" ]
  | _ -> false

let%test "a missing required field has code \"required\"; a type mismatch has code \"type\"" =
  let c = Sift.(seal (record (fun a -> a) |> field (req "n" int) (fun v -> v))) in
  (match Sift.decode c (B.doc []) with Error [ e ] -> e.Sift.code = "required" | _ -> false)
  && match Sift.decode c (B.doc [ ("n", B.str "x") ]) with Error [ e ] -> e.Sift.code = "type" | _ -> false

type tree = { v : string; kids : tree list }

let tree_codec =
  Sift.(fix (fun tree -> seal (record (fun v kids -> { v; kids }) |> field (req "v" string) (fun t -> t.v) |> field (opt_list "kids" tree) (fun t -> t.kids))))

let%test "fix: a recursive tree round-trips at depth" =
  let t = { v = "root"; kids = [ { v = "a"; kids = [] }; { v = "b"; kids = [ { v = "b1"; kids = [] } ] } ] } in
  match Sift.decode tree_codec (Sift.to_bson tree_codec t) with Ok t' -> t' = t | Error _ -> false
let%test "fix: a nested decode error is still path-tagged" =
  ( match Sift.decode tree_codec (B.doc [ ("v", B.str "r"); ("kids", B.array [ B.doc [ ("v", B.int 5) ] ]) ]) with Error (e :: _) -> e.Sift.path <> [] | _ -> false)

let%test "from_string: native OR stringly number, then the inner checks run" =
  let c = Sift.(from_string (min_i 1 int)) in
  (match Sift.decode c (B.int 5) with Ok 5 -> true | _ -> false)
  && (match Sift.decode c (B.str "5") with Ok 5 -> true | _ -> false)
  && err (Sift.decode c (B.str "0")) (* parsed to 0, then min_i 1 rejects *)
  && err (Sift.decode c (B.str "abc")) (* unparseable → type error *)
let%test "from_string: bool/float coercions" =
  (match Sift.decode Sift.(from_string bool) (B.str "true") with Ok true -> true | _ -> false) && (match Sift.decode Sift.(from_string float) (B.str "2.5") with Ok 2.5 -> true | _ -> false)
let%test "from_string: encode stays native, reflects as the inner type" =
  (match Sift.to_bson (Sift.from_string Sift.int) 7 with B.Int 7 -> true | _ -> false) && Sift.view Sift.(from_string int) = Sift.V_int

let%test "map: round-trips through a transform both ways" =
  let c = Sift.(map (fun s -> `Tag s) (function `Tag s -> s) string) in
  (match Sift.decode c (B.str "x") with Ok (`Tag "x") -> true | _ -> false) && (match Sift.to_bson c (`Tag "y") with B.String "y" -> true | _ -> false)

let bag_c =
  Sift.(
    seal
      (record (fun s n f b d i -> (s, n, f, b, d, i))
      |> field (req "s" string) (fun (s, _, _, _, _, _) -> s)
      |> field (req "n" int) (fun (_, n, _, _, _, _) -> n)
      |> field (req "f" float) (fun (_, _, f, _, _, _) -> f)
      |> field (req "b" bool) (fun (_, _, _, b, _, _) -> b)
      |> field (req "d" date) (fun (_, _, _, _, d, _) -> d)
      |> field (req "i" id) (fun (_, _, _, _, _, i) -> i)))

let noted =
  Sift.(
    fields
      [ member (req "s" string) (fun (s, _, _) -> s); member (req "n" (min_i 1 int)) (fun (_, n, _) -> n); member (opt "note" string) (fun (_, _, note) -> note) ]
      (fun from ->
        let s = pull from (req "s" string) in
        let n = pull from (req "n" (min_i 1 int)) in
        (s, n, pull from (opt "note" string))))

let opt_c = Sift.(seal (record (fun a b -> (a, b)) |> field (opt "a" string) fst |> field (opt_list "b" int) snd))
let list_c = Sift.(seal (record (fun xs -> xs) |> field (req "xs" (list (non_empty string))) (fun xs -> xs)))
let map_c = Sift.(seal (record (fun m -> m) |> field (req "m" (str_map int)) (fun m -> m)))

let nested_c =
  let author =
    Sift.(seal (record (fun n e -> (n, e)) |> field (req "name" (non_empty string)) fst |> field (req "email" (email string)) snd))
  in
  Sift.(seal (record (fun t a -> (t, a)) |> field (req "title" (max_len 5 string)) fst |> field (req "author" author) snd))

type figure = Circle of float | Rect of (float * float)

let figure_c =
  Sift.(
    variant ~tag:"kind"
      [ case "circle" (record (fun r -> r) |> field (req "r" float) (fun r -> r)) ~inj:(fun r -> Circle r) ~proj:(function Circle r -> Some r | _ -> None);
        case "rect" (record (fun w h -> (w, h)) |> field (req "w" float) fst |> field (req "h" float) snd) ~inj:(fun (w, h) -> Rect (w, h)) ~proj:(function Rect (w, h) -> Some (w, h) | _ -> None) ])

let coerce_c = Sift.(seal (record (fun n -> n) |> field (req "n" (from_string (min_i 1 int))) (fun n -> n)))
let bson_c = Sift.(seal (record (fun v -> v) |> field (req "v" bson) (fun v -> v)))
let range_c = Sift.(seal (record (fun lo hi -> (lo, hi)) |> field (req "lo" int) fst |> field (req "hi" int) snd |> checking (fun (lo, hi) -> lo <= hi) "lo must be <= hi"))

let%test "equal — reflexive, distinguishes fields, variant cases" =
  let v = ("hi", 42, 3.5, true, 1L, "id") in
  Sift.equal bag_c v v
  && (not (Sift.equal bag_c v ("hi", 43, 3.5, true, 1L, "id")))
  && Sift.equal opt_c (None, []) (None, [])
  && (not (Sift.equal opt_c (Some "x", []) (None, [])))
  && Sift.equal figure_c (Circle 2.0) (Circle 2.0)
  && (not (Sift.equal figure_c (Circle 2.0) (Rect (2.0, 3.0))))
  && Sift.equal list_c [ "a"; "b" ] [ "a"; "b" ]
  && (not (Sift.equal list_c [ "a"; "b" ] [ "a"; "c" ]))
  && not (Sift.equal list_c [ "a" ] [ "a"; "b" ])

let%test "compare — total order, consistent with equal, sorts correctly" =
  Sift.compare bag_c ("a", 1, 0., true, 0L, "x") ("a", 1, 0., true, 0L, "x") = 0
  && Sift.compare bag_c ("a", 1, 0., true, 0L, "x") ("a", 2, 0., true, 0L, "x") < 0
  && Sift.compare figure_c (Circle 1.0) (Rect (1., 1.)) < 0 (* Circle declared before Rect *)
  && (let sorted = List.sort (Sift.compare range_c) [ (3, 9); (1, 2); (2, 5); (1, 1) ] in sorted = [ (1, 1); (1, 2); (2, 5); (3, 9) ])

let%test "default — sensible zeros; round-trips through encode/decode" =
  Sift.default bag_c = ("", 0, 0.0, false, 0L, "")
  && Sift.default opt_c = (None, [])
  && Sift.default list_c = []
  && (match Sift.default figure_c with Circle 0.0 -> true | _ -> false)
  && Sift.default nested_c = ("", ("", "")) (* nested record built from leaf defaults *)
  && Sift.default coerce_c = 0 (* structural zero — note 0 would fail this shape's [min_i 1] on validation *)
  && (match Sift.decode bag_c (Sift.to_bson bag_c (Sift.default bag_c)) with Ok ("", 0, 0.0, false, 0L, "") -> true | _ -> false)

let%test "encode_json — relaxed (plain) JSON, round-trips, escapes, no extended wrapping" =
  let rt : 'a. 'a Sift.t -> 'a -> bool =
   fun c v -> match Sift.decode_json c (Sift.encode_json c v) with Ok v' -> Sift.equal c v v' | Error _ -> false
  in
  let contains hay sub =
    let hl = String.length hay and sl = String.length sub in
    let rec go i = i + sl <= hl && (String.sub hay i sl = sub || go (i + 1)) in
    go 0
  in
  rt bag_c ("hi\"x\\y", 42, 3.5, true, 1700000000000L, "507f1f77bcf86cd799439011")
  && rt opt_c (Some "x", [ 1; 2; 3 ])
  && rt opt_c (None, [])
  && rt list_c [ "a"; "b\nc"; "d" ] (* non-empty elements: list_c's element has non_empty *)
  && rt figure_c (Rect (3.0, 4.0))
  && rt nested_c ("ok", ("Ada", "ada@x.io"))
  && (let j = Sift.encode_json bag_c ("x", 42, 1.0, true, 0L, "abc") in contains j "42" && contains j "\"abc\"" && not (contains j "$number") && not (contains j "$oid"))

let%test "a text is UTF-8: U+FFFD stands for other bytes on the way out, and on the way in they are refused" =
  let refused s = match Sift.decode_json Sift.string s with Error [ e ] -> e.Sift.code = "json" | _ -> false in
  Sift.encode_json Sift.string "Gr\xc3\xbc\xc3\x9fe\n" = "\"Grüße\\n\""
  && Sift.encode_json Sift.string "a\xffb" = "\"a\u{FFFD}b\""
  && Sift.decode_json Sift.string "\"Gr\xc3\xbc\xc3\x9fe\"" = Ok "Grüße"
  && refused "\"a\xffb\"" && refused {|"\udc00"|} && refused {|"\ud83e"|}

let%test "decode_json parses relaxed JSON (numbers/escapes/unicode/nesting), validates, rejects junk" =
  (match Sift.decode_json bag_c {|{"s":"a\nb","n":42,"f":3.5,"b":true,"d":1700000000000,"i":"507f1f77bcf86cd799439011"}|} with
   | Ok ("a\nb", 42, 3.5, true, 1700000000000L, "507f1f77bcf86cd799439011") -> true
   | _ -> false)
  && (match Sift.decode_json Sift.string {|"café"|} with Ok "café" -> true | _ -> false) (* \u + UTF-8 *)
  && (match Sift.decode_json (Sift.list Sift.int) "[1, 2, 3]" with Ok [ 1; 2; 3 ] -> true | _ -> false)
  && (match Sift.decode_json noted {|{"s":"x","n":0}|} with Error _ -> true | _ -> false) (* n < min_i 1 *)
  && (match Sift.decode_json bag_c "not json" with Error [ e ] -> e.Sift.code = "json" | _ -> false)
  && (match Sift.decode_json Sift.int "42 oops" with Error [ e ] -> e.Sift.code = "json" | _ -> false) (* trailing data *)
  && (match Sift.decode_json (Sift.list Sift.int) "[1, 2" with Error _ -> true | _ -> false) (* unterminated *)

let%test "bson: the dynamic escape round-trips an arbitrary rich Bson.t value" =
  let v = B.doc [ ("a", B.array [ B.int 1; B.Float 2.5; B.bool true ]); ("o", B.oid "507f1f77bcf86cd799439011"); ("d", B.date 99L); ("big", B.Int64 9000000000L) ] in
  (match Sift.decode bson_c (Sift.to_bson bson_c v) with Ok v' -> Sift.equal bson_c v v' | _ -> false)
  && (match Sift.decode bson_c (Sift.to_bson bson_c B.Null) with Ok B.Null -> true | _ -> false)

type status = Open | In_progress | Closed

let status_c = Sift.enum [ ("open", Open); ("in_progress", In_progress); ("closed", Closed) ]

let%test "enum: names decode to their constructors and encode back" =
  (match Sift.decode status_c (B.str "in_progress") with Ok In_progress -> true | _ -> false)
  && (match Sift.to_bson status_c Closed with B.String "closed" -> true | _ -> false)
  && (match Sift.decode_json (Sift.list status_c) {|["open","closed"]|} with Ok [ Open; Closed ] -> true | _ -> false)

let%test "enum: an unknown name is ONE error naming the allowed set, coded one_of" =
  match Sift.decode status_c (B.str "archived") with
  | Error [ e ] -> e.Sift.code = "one_of" && e.Sift.msg = "must be one of: open, in_progress, closed"
  | _ -> false

let%test "enum: inside a record, the field path and the derived equal/compare work" =
  let c = Sift.(record (fun title status -> (title, status)) |> field (req "title" string) fst |> field (req "status" status_c) snd |> seal) in
  (match Sift.decode c (B.doc [ ("title", B.str "x"); ("status", B.str "nope") ]) with
   | Error [ e ] -> e.Sift.path = [ "status" ]
   | _ -> false)
  && Sift.equal status_c Open Open && not (Sift.equal status_c Open Closed)

(* [size] must agree with the real encoder *)
let%test "lengths count characters, not bytes: the form, the server and $jsonSchema agree" =
  let c = Sift.(min_len 2 (max_len 4 string)) in
  ok (Sift.decode c (B.str "Über")) (* 4 characters, 5 bytes *)
  && ok (Sift.decode c (B.str "ñö"))
  && err (Sift.decode c (B.str "Übers"))
  && err (Sift.decode c (B.str "ü"))
  && ok (Sift.decode Sift.(max_len 1 string) (B.str "🦊")) (* one code point, four bytes *)

let%test "every refinement says it in the app's words when given ?msg" =
  let said c v m = match Sift.decode c v with Error [ e ] -> e.Sift.msg = m | _ -> false in
  said Sift.(multiple_of ~msg:"Whole cents only" 0.01 float) (B.float 0.005) "Whole cents only"
  && said Sift.(unique_items ~msg:"Each tag once" (list string)) (B.Array [ B.str "a"; B.str "a" ]) "Each tag once"
  && said Sift.(max_len ~msg:"Keep it short" 2 string) (B.str "abc") "Keep it short"

let paths = function Ok _ -> [] | Error errors -> List.map (fun (e : Sift.error) -> (String.concat "." e.path, e.code)) errors

let%test "all that is wrong is told at once: what is missing, of another type, and against a rule" =
  let wrong = B.doc [ ("name", B.str "J"); ("addr", B.doc [ ("zip", B.int 5) ]); ("till", B.str "x") ] in
  Hunt_unit.check_eq "what is told"
    ~expected:[ ("name", "min_len"); ("addr.zip", "type"); ("from", "required"); ("till", "type") ]
    ~got:(paths (Sift.decode person_c wrong));
  paths (Sift.decode noted (B.doc [ ("s", B.int 1); ("n", B.int 0) ])) = [ ("s", "type"); ("n", "min") ]

let%test "the fields of a document stand in any order, and there may be others between them" =
  let shuffled = B.doc [ ("note", B.str "hi"); ("x", B.Null); ("n", B.int 5); ("y", B.int 1); ("s", B.str "a") ] in
  Sift.decode noted shuffled = Ok ("a", 5, Some "hi") && Sift.decode noted (B.doc [ ("n", B.int 5); ("s", B.str "a") ]) = Ok ("a", 5, None)

let%test "of a name that stands there twice the first one counts, as in the database" =
  Sift.decode noted (B.doc [ ("s", B.str "a"); ("s", B.str "b"); ("n", B.int 1); ("n", B.int 2) ]) = Ok ("a", 1, None)

let%test "a whole number is read in each of the three types of the database" =
  List.for_all (fun v -> Sift.decode Sift.int v = Ok 7) [ B.Int 7; B.Int64 7L; B.Float 7. ]
  && List.for_all (fun v -> err (Sift.decode Sift.int v)) [ B.Float 7.5; B.Float nan; B.Float infinity; B.Float 1e300; B.str "7"; B.Null ]
  && Sift.decode Sift.float (B.Int 7) = Ok 7. && Sift.decode Sift.date (B.Int64 7L) = Ok 7L

let%test "a rule of a whole case holds there and back" =
  let codec =
    Sift.(
      variant ~tag:"kind"
        [ case "span" (record (fun a b -> (a, b)) |> field (req "a" int) fst |> field (req "b" int) snd |> checking (fun (a, b) -> a <= b) "is the wrong way round")
            ~inj:Fun.id ~proj:Option.some ])
  in
  let said = function Error [ (e : Sift.error) ] -> e.msg = "is the wrong way round" | _ -> false in
  said (Sift.validate codec (2, 1)) && said (Sift.encode_checked codec (2, 1)) && ok (Sift.encode_checked codec (1, 2))
  && said (Sift.decode codec (B.doc [ ("kind", B.str "span"); ("a", B.int 2); ("b", B.int 1) ]))

let%test "a text is tidied before it is measured, in whichever order both are written" =
  let after = Sift.(max_len 2 (trim string)) and before = Sift.(trim (max_len 2 string)) in
  List.for_all (fun c -> Sift.decode c (B.str "  ab  ") = Ok "ab" && Sift.encode_checked c "  ab  " = Ok (B.str "ab") && ok (Sift.validate c "  ab  ")) [ after; before ]

(* what is read at once, and what is wrong, are found in two different ways *)
let%prop "what is refused always has a reason, and what is read has none against it" = fun (parts : (int * int) list) ->
  let names = [| "s"; "n"; "note"; "name"; "addr"; "from"; "till"; "kind"; "amount"; "floor"; "step"; "x" |] in
  let values =
    [| B.str "abc"; B.str ""; B.str "fixed"; B.str "auction"; B.Int 0; B.Int 7; B.Int64 7L; B.Float 2.; B.Float 0.5; B.Float nan; B.Null; B.Date 5L; B.Array [ B.str "a" ];
       B.doc [ ("zip", B.str "123") ]; B.doc [ ("zip", B.str "12") ]; B.doc [] |]
  in
  let pick from n = from.((n land max_int) mod Array.length from) in
  let document = B.doc (List.map (fun (name, value) -> (pick names name, pick values value)) parts) in
  let agrees codec = match Sift.decode codec document with Error errors -> errors <> [] | Ok v -> Sift.validate codec v = Ok () in
  agrees noted && agrees person_c && agrees price_c
