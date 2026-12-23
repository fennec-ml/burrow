(* The sort keys that lib/collation/collate.c makes are those that Sort_key.make does. *)
open Support
open Burrow_collation

external collate : string array -> string -> Bytes.t -> int = "burrow_sort_key" [@@noalloc]

let is_done_in_c letters text = collate letters text (Bytes.create ((13 * String.length text) + 8)) >= 0

let rec order_of (language : Language.t) =
  Language.order language ~base:(match language.like with None -> Once.get Root.order | Some name -> order name)
and order name = order_of (List.find (fun (l : Language.t) -> l.name = name) Languages_table.all)

(* whether C has done it, if both say the same of this text *)
let same order settings =
  let { Query.Collation.key; letters; document } = Letters.collation order settings and expected = Sort_key.make order settings in
  fun text ->
    if not (String.equal (key text) (expected text)) then fail (Printf.sprintf "%S with %s" text (show document));
    is_done_in_c letters text

(* ---- any text ---------------------------------------------------------------------- *)

let pick a = a.(Random.int (Array.length a))
let utf8 c = let b = Buffer.create 4 in Buffer.add_utf_8_uchar b (Uchar.of_int c); Buffer.contents b
let all = Array.of_list (List.filter Uchar.is_valid (Order.characters (Once.get Root.order)))
let those is = Array.of_list (List.filter (is (Once.get Root.order)) (Array.to_list all))
let marks = those (fun order c -> Order.class_of order c > 0)
let composed = those (fun order c -> Order.composed (Order.find order c))

let some_settings usual : Settings.t =
  let one_of n = Random.int n = 0 in
  { usual with
    strength = 1 + Random.int 3;
    case_level = one_of 4;
    case_first = pick [| usual.Settings.case_first; Off; Lower; Upper |];
    numeric_ordering = one_of 4;
    alternate = (if one_of 3 then Shifted else usual.alternate);
    max_variable = (if one_of 2 then Space else Punct);
    normalization = one_of 3 || usual.normalization;
    backwards = one_of 3 }

(* much of it is what this language sorts as one letter, or begins like it *)
let part longer =
  match Random.int 16 with
  | 0 | 1 | 2 -> utf8 (0x20 + Random.int 0x5f)
  | 3 -> string_of_int (Random.int (pick [| 10; 1000; 100_000; 3_000_000 |]))
  | 4 | 5 | 6 -> String.concat "" (List.map utf8 (pick longer))
  | 7 -> utf8 (List.hd (pick longer))
  | 8 | 9 -> utf8 (pick marks)
  | 10 | 11 -> utf8 (pick composed)
  | 12 -> utf8 (pick all)
  | 13 -> utf8 (pick [| 0xac00 + Random.int 11172; 0x4e00 + Random.int 0x5200; 0x10000 + Random.int 0x100000 |])
  | 14 -> "\u{fffe}"
  | _ -> String.make 1 (Char.chr (Random.int 256))

(* how many there are for each language *)
let texts = Option.value ~default:60 (Option.bind (Sys.getenv_opt "BURROW_ROUNDS") int_of_string_opt)

let%test_unit "a text has one sort key, whoever makes it [budget 10s: it asks in all languages]" =
  Random.init 11;
  let in_c = ref 0 and asked = ref 0 in
  let ask (language : Language.t) =
    let order = order_of language in
    let same = same order (some_settings language.usual) and longer = Array.of_list (Order.longer order) in
    for _ = 1 to texts do
      incr asked;
      if same (String.concat "" (List.init (Random.int 7) (fun _ -> part longer))) then incr in_c
    done
  in
  List.iter ask Languages_table.all;
  check (Printf.sprintf "C did %d of %d" !in_c !asked) (2 * !in_c > !asked)

(* ---- those that people write ------------------------------------------------------------ *)

(* Languages in which letters are written together, or have marks on them, or are sorted before the one behind them. *)
let%test_unit "C knows the usual texts of a language" =
  let ask (name, text) =
    let { Language.usual; _ } = List.find (fun (l : Language.t) -> l.name = name) Languages_table.all in
    check (Printf.sprintf "%s: %s" name text) (same (order name) usual text)
  in
  List.iter ask
    [ ("en", "He said: “naïve café” – it's 5 € … \u{1f44d}\u{1f3fd}"); ("de", "Müßiggang, Größe Übung"); ("cs", "Příliš žluťoučký kůň, chata");
      ("da", "Århus, Aabenraa, smørrebrød"); ("hr", "Ljubičica i Njemačka, Hodžić"); ("hu", "Árvíztűrő tükörfúrógép, gyors dzsem");
      ("tr", "İstanbul'da güneşli bir gün"); ("vi", "Nguyễn Văn Thắng, Tiếng Việt"); ("el", "Ελληνικό κείμενο, ΆΈΉ");
      ("ru", "Съешь ещё этих булок, йод"); ("ka", "ქართული ტექსტი"); ("he", "טקסט בעברית"); ("ar", "النص العربي هنا"); ("fa", "متن فارسی اینجاست");
      ("hi", "नमस्ते दुनिया, यह हिन्दी में है"); ("bn", "বাংলা ভাষায় লেখা পাঠ্য"); ("ta", "தமிழ் மொழியில் ஒரு வாக்கியம்");
      ("si", "සිංහල භාෂාවෙන් වාක්‍යයක්"); ("th", "เพื่อนรู้จักผู้คนอยู่ที่นี่"); ("lo", "ພາສາລາວແມ່ນງາມ");
      ("my", "မြန်မာဘာသာစကား"); ("km", "ភាសាខ្មែរស្អាត"); ("am", "በአማርኛ የተጻፈ ጽሑፍ"); ("ja", "日本語のテキスト、ひらがなとカタカナー");
      ("ko", "한국어로 된 텍스트입니다"); ("zh", "中文文本 你好世界"); ("zh_Hant", "繁體中文 你好世界") ]

(* ---- those in which much can go wrong ------------------------------------------------- *)

let%test_unit "a letter is not always what it is by itself" =
  let settings = Settings.root in
  let ask (name, settings, texts) = List.iter (fun text -> ignore (same (order name) settings text)) texts in
  List.iter ask
    [ (* the ring belongs to the a, over the dot below, and aa is a letter, but not with the ring of the second one *)
      ("da", settings, [ "a\u{323}\u{30a}"; "\u{1ea1}\u{30a}"; "\u{e2}\u{30a}"; "a\u{e5}"; "a\u{e1}" ]);
      (* the letter d\u{17e} can be written in three ways, and \u{17a} is no part of it *)
      ("hr", settings, [ "d\u{17e}ep"; "dz\u{30c}ep"; "d\u{17e}\u{323}"; "d\u{17a}"; "D\u{17d}\u{30c}" ]);
      (* the sign for Kelvin is a K, and in Ewe kp is a letter *)
      ("ee", settings, [ "\u{212a}p"; "\u{212a}\u{301}p" ]);
      (* here 'y is one, unless an apostrophe does not count, and nor does a mark on it *)
      ("ha", { settings with alternate = Shifted }, [ "a'y"; "a'"; "a'\u{301}y"; "a \u{301}"; "\u{201c}\u{301}"; "\u{fdd1}\u{201c}" ]);
      (* marks that change places before they are one *)
      ("bo", { settings with normalization = true }, [ "\u{f40}\u{f74}\u{f71}"; "\u{f71}\u{f39}\u{f72}"; "\u{f73}\u{f39}"; "\u{e4}\u{323}" ]);
      ("cs", { settings with normalization = true }, [ "\u{125}\u{323}"; "c\u{125}"; "c\u{125}\u{323}" ]);
      ("vi", { settings with normalization = true }, [ "o\u{302}\u{31b}"; "\u{f4}\u{31b}"; "o\u{31b}\u{302}" ]);
      ("my", { settings with normalization = true }, [ "\u{1037}\u{1038}"; "\u{1037}\u{1039}\u{1038}"; "\u{1014}\u{103a}\u{1037}"; "\u{1014}\u{1037}\u{103a}" ]);
      ("bo", settings, [ "\u{f71}\u{f73}" ]);
      ("th", { settings with normalization = true }, [ "\u{e23}\u{e39}\u{e49}"; "\u{e23}\u{e49}\u{e39}" ]);
      (* vowels in Arabic have a third weight of two bytes *)
      ("ar", settings, [ "\u{643}\u{64e}\u{62a}\u{64e}\u{628}\u{64e}" ]);
      (* a character of three bytes with eighteen letters *)
      ("en", settings, [ String.concat "" (List.init 9 (fun _ -> "\u{fdfa}")); "\u{bd}\u{bd}\u{bd}\u{bd}" ]) ]

(* Below 74 they have two bytes, below 10234 three, and below 1042490 four; larger ones are for OCaml, and digits of other scripts. *)
let%test_unit "numbers that go by their value" =
  let same = same (order "en") { Settings.root with numeric_ordering = true } in
  let numbers = List.map string_of_int [ 0; 9; 73; 74; 75; 327; 328; 10233; 10234; 10487; 10488; 74749; 74750; 1042489 ] @ [ "000"; "007"; "0001042489" ] in
  List.iter (fun n -> check n (same n && same ("a" ^ n ^ "b"))) numbers;
  List.iter (fun n -> check n (not (same n))) [ "1042490"; "99999999999999999999"; "1\u{661}"; "\u{661}1" ]

(* Weights that are the usual ones are written as how many they are, up to 33 or 97 to a byte. *)
let%test_unit "rows of any length" =
  let of_language (name, case_first) =
    let settings strength backwards = { Settings.root with strength; case_first; backwards } in
    let ways = List.map (same (order name)) [ settings 1 false; settings 2 false; settings 2 true; settings 3 false ] in
    let row n c = String.concat "" (List.init n (fun _ -> c)) in
    let rows n (a, b) = [ row n a; row n a ^ b; row n a ^ b ^ row n a; b ^ row n a ^ b; row n b ^ a ] in
    let ask text = List.iter (fun same -> check (Printf.sprintf "C knows %s %S" name text) (same text)) ways in
    List.iter
      (fun n -> List.iter (fun pair -> List.iter ask (rows n pair)) [ ("a", "B"); ("a", "\u{e9}"); ("\u{434}", "a"); ("\u{434}", "\u{416}") ])
      [ 1; 2; 32; 33; 34; 65; 66; 67; 96; 97; 98; 193; 194; 195; 500 ]
  in
  List.iter of_language [ ("en", Off); ("da", Upper); ("ru", Lower) ]

let%test_unit "a text that is too long for one call" =
  let { Query.Collation.key; letters; _ } = Option.get (vars (List.nth collations 1)).collation in
  let long = String.make (1 lsl 18) 'a' in
  check "of so many bytes" (is_done_in_c letters long && String.equal (key long) (key (String.uppercase_ascii long)));
  check "or one more" ((not (String.equal (key (long ^ "b")) (key long))) && String.equal (key (long ^ "b")) (key (long ^ "B")))

(* As a real mongod shows them, with a dot here for each U+FFFD that it counts. *)
let%test_unit "bytes that are no character count as one if they begin like one" =
  let { Query.Collation.key; letters; _ } = Option.get (vars (List.hd collations)).collation in
  let shown text = String.concat "\u{fffd}" (String.split_on_char '.' text) in
  List.iter
    (fun (bytes, text) ->
      check (Printf.sprintf "%S" bytes) (String.equal (key bytes) (key (shown text)));
      check (Printf.sprintf "%S is for OCaml" bytes) (not (is_done_in_c letters bytes)))
    [ ("\x80\x80", ".."); ("\xff", "."); ("\xfe\x80", ".."); ("\xc3", "."); ("\xc3A", ".A"); ("\xc0\x80", "."); ("\xc3\xa4\x80", "\u{e4}.");
      ("\xe4\xb8A", ".A"); ("\xe0\x81\x81", "."); ("\xe4\xb8\xe4\xb8\x80", ".\u{4e00}"); ("\xed\xa0\x80\xed\xb0\x80", ".."); ("\xf0\x9f\x98", ".");
      ("\xf0\x9f\x98\x80\x80", "\u{1f600}."); ("\xf0\x80\x81\x81", "."); ("\xf5\x80\x80\x80", "."); ("\xf8\x88\x80\x80\x80\x80", "..");
      ("\xfc\x84\x80\x80\x80\x80", ".") ]

let () = exit (run ())
