(* Pure OCaml, so that it is the same in the browser. UTF-8 goes through as it is: only the quote, the backslash and control characters are
   escaped, and an escape that comes in, half pairs included, becomes UTF-8. Whole numbers are written as such. *)

type t =
  | Null
  | Bool of bool
  | Number of float
  | String of string
  | List of t list
  | Obj of (string * t) list

(* ---- serialize ----------------------------------------------------------- *)

let escaped = function
  | '"' -> "\\\""
  | '\\' -> "\\\\"
  | '\n' -> "\\n"
  | '\r' -> "\\r"
  | '\t' -> "\\t"
  | '\b' -> "\\b"
  | '\012' -> "\\f"
  | c -> Printf.sprintf "\\u%04x" (Char.code c)

(* What needs no escape is copied in runs, and most texts have nothing else. For bytes that are no letter, as those of a text that was cut in
   the middle of one, stands U+FFFD, as wherever a browser reads them. *)
let write_text (buf : Buffer.t) (s : string) =
  let rec run start at =
    if at = String.length s then Buffer.add_substring buf s start (at - start)
    else
      match String.unsafe_get s at with
      | ('"' | '\\' | '\000' .. '\031') as c -> instead start at (escaped c) (at + 1)
      | '\032' .. '\127' -> run start (at + 1)
      | _ ->
        let letter = String.get_utf_8_uchar s at in
        let next = at + Uchar.utf_decode_length letter in
        if Uchar.utf_decode_is_valid letter then run start next else instead start at "\u{FFFD}" next
  and instead start at text next =
    Buffer.add_substring buf s start (at - start);
    Buffer.add_string buf text;
    run next next
  in
  Buffer.add_char buf '"';
  run 0 0;
  Buffer.add_char buf '"'

(* the integral cutoff shared by serialize and (in Ejson) the Int/Float decode boundary *)
let int_cutoff = 1e15

let write_int buf n =
  let rec digits n =
    if n >= 10 then digits (n / 10);
    Buffer.add_char buf (Char.unsafe_chr (48 + (n mod 10)))
  in
  if n >= 0 then digits n
  else if n = min_int then Buffer.add_string buf (string_of_int n)
  else (Buffer.add_char buf '-'; digits (-n))

let number_to_string (f : float) : string =
  (* JSON has no NaN/Infinity; match JSON.stringify and emit null rather than invalid wire bytes *)
  if not (Float.is_finite f) then "null"
  else if Float.is_integer f && Float.abs f < int_cutoff then Int64.to_string (Int64.of_float f) (* an [int] has 32 bits in JavaScript *)
  else Bson.float_to_string f

let bson_of_number f : Bson.t =
  if Float.is_integer f && Float.abs f < int_cutoff then
    let n = Int64.of_float f in
    if Int64.equal (Int64.of_int (Int64.to_int n)) n then Int (Int64.to_int n) else Int64 n
  else Float f

let rec write (buf : Buffer.t) (j : t) =
  match j with
  | Null -> Buffer.add_string buf "null"
  | Bool true -> Buffer.add_string buf "true"
  | Bool false -> Buffer.add_string buf "false"
  | Number f -> Buffer.add_string buf (number_to_string f)
  | String s -> write_text buf s
  | List xs ->
      Buffer.add_char buf '[';
      List.iteri (fun i x -> if i > 0 then Buffer.add_char buf ','; write buf x) xs;
      Buffer.add_char buf ']'
  | Obj kvs ->
      Buffer.add_char buf '{';
      List.iteri
        (fun i (k, v) ->
          if i > 0 then Buffer.add_char buf ',';
          write_text buf k;
          Buffer.add_char buf ':';
          write buf v)
        kvs;
      Buffer.add_char buf '}'

let to_string (j : t) : string =
  let buf = Buffer.create 256 in
  write buf j;
  Buffer.contents buf

(* ---- parse --------------------------------------------------------------- *)

exception Parse_error of string

let () = Printexc.register_printer (function Parse_error why -> Some ("a text that cannot be read: " ^ why) | _ -> None)

type 'a makers = {
  null : 'a;
  bool : bool -> 'a;
  number : string -> 'a;
  string : string -> 'a;
  list : 'a list -> 'a;
  obj : (string * 'a) list -> 'a;
}

let read ?(half = fun () -> 0xFFFD) (make : 'a makers) (s : string) : 'a =
  let n = String.length s in
  let pos = ref 0 in
  let depth = ref 0 in
  let fail msg = raise (Parse_error (Printf.sprintf "%s at %d%s" msg !pos (if !pos < n then "" else ", where the text ends"))) in
  let peek () = if !pos < n then s.[!pos] else '\000' in
  let adv () = incr pos in
  let rec skip_ws () =
    if !pos < n then
      match s.[!pos] with ' ' | '\t' | '\n' | '\r' -> adv (); skip_ws () | _ -> ()
  in
  let expect c = if peek () = c then adv () else fail (Printf.sprintf "expected %c" c) in
  (* encode a Unicode code point as UTF-8 into buf *)
  let add_utf8 buf cp =
    if cp < 0x80 then Buffer.add_char buf (Char.chr cp)
    else if cp < 0x800 then (
      Buffer.add_char buf (Char.chr (0xC0 lor (cp lsr 6)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else if cp < 0x10000 then (
      Buffer.add_char buf (Char.chr (0xE0 lor (cp lsr 12)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
    else (
      Buffer.add_char buf (Char.chr (0xF0 lor (cp lsr 18)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 12) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor ((cp lsr 6) land 0x3F)));
      Buffer.add_char buf (Char.chr (0x80 lor (cp land 0x3F))))
  in
  let hex4 () =
    let v = ref 0 in
    for _ = 1 to 4 do
      let c = peek () in
      let d =
        match c with
        | '0' .. '9' -> Char.code c - Char.code '0'
        | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
        | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
        | _ -> fail "bad \\u escape"
      in
      v := (!v * 16) + d;
      adv ()
    done;
    !v
  in
  (* where the letters from here on that stand for themselves end *)
  let rec plain at =
    if at < n && (match String.unsafe_get s at with '"' | '\\' | '\000' .. '\031' -> false | _ -> true) then plain (at + 1) else at
  in
  let parse_escaped () =
    let buf = Buffer.create 64 in
    let rec loop () =
      if !pos >= n then fail "unterminated string";
      let c = s.[!pos] in
      adv ();
      match c with
      | '"' -> ()
      | '\\' -> (
          let e = peek () in
          adv ();
          match e with
          | '"' -> Buffer.add_char buf '"'; loop ()
          | '\\' -> Buffer.add_char buf '\\'; loop ()
          | '/' -> Buffer.add_char buf '/'; loop ()
          | 'n' -> Buffer.add_char buf '\n'; loop ()
          | 'r' -> Buffer.add_char buf '\r'; loop ()
          | 't' -> Buffer.add_char buf '\t'; loop ()
          | 'b' -> Buffer.add_char buf '\b'; loop ()
          | 'f' -> Buffer.add_char buf '\012'; loop ()
          | 'u' ->
              let cp = hex4 () in
              let cp =
                if cp >= 0xD800 && cp <= 0xDBFF then (
                  (* high surrogate; expect a \uXXXX low surrogate *)
                  if peek () = '\\' then (
                    adv ();
                    if peek () = 'u' then (
                      adv ();
                      let lo = hex4 () in
                      if lo >= 0xDC00 && lo <= 0xDFFF then
                        0x10000 + ((cp - 0xD800) lsl 10) + (lo - 0xDC00)
                      else half ())
                    else half ())
                  else half ())
                else if cp >= 0xDC00 && cp <= 0xDFFF then half () (* lone low surrogate *)
                else cp
              in
              add_utf8 buf cp;
              loop ()
          | _ -> fail "bad escape")
      | c when c < ' ' -> fail "control character"
      | _ ->
        let start = !pos - 1 in
        pos := plain !pos;
        Buffer.add_substring buf s start (!pos - start);
        loop ()
    in
    loop ();
    Buffer.contents buf
  in
  let parse_string () =
    expect '"';
    let start = !pos in
    let stop = plain start in
    if stop < n && s.[stop] = '"' then (pos := stop + 1; String.sub s start (stop - start)) else parse_escaped ()
  in
  let rec parse_value () =
    skip_ws ();
    match peek () with
    | '"' -> make.string (parse_string ())
    | '{' -> incr depth; if !depth > 1000 then fail "nesting too deep"; let v = parse_obj () in decr depth; v
    | '[' -> incr depth; if !depth > 1000 then fail "nesting too deep"; let v = parse_arr () in decr depth; v
    | 't' -> lit "true" (make.bool true)
    | 'f' -> lit "false" (make.bool false)
    | 'n' -> lit "null" make.null
    | c when c = '-' || (c >= '0' && c <= '9') -> parse_number ()
    | _ -> fail "expected a value"
  and lit word v =
    let len = String.length word in
    if !pos + len <= n && String.sub s !pos len = word then (pos := !pos + len; v)
    else fail ("expected " ^ word)
  and parse_number () =
    let start = !pos in
    let is_digit c = c >= '0' && c <= '9' in
    let digits () = if is_digit (peek ()) then while is_digit (peek ()) do adv () done else fail "expected a digit" in
    if peek () = '-' then adv ();
    if peek () = '0' then adv () else digits ();
    if peek () = '.' then (adv (); digits ());
    (match peek () with
    | 'e' | 'E' -> adv (); (match peek () with '+' | '-' -> adv () | _ -> ()); digits ()
    | _ -> ());
    make.number (String.sub s start (!pos - start))
  and parse_arr () =
    expect '[';
    skip_ws ();
    if peek () = ']' then (adv (); make.list [])
    else (
      let acc = ref [] in
      let rec loop () =
        let v = parse_value () in
        acc := v :: !acc;
        skip_ws ();
        match peek () with
        | ',' -> adv (); loop ()
        | ']' -> adv ()
        | _ -> fail "expected , or ]"
      in
      loop ();
      make.list (List.rev !acc))
  and parse_obj () =
    expect '{';
    skip_ws ();
    if peek () = '}' then (adv (); make.obj [])
    else (
      let acc = ref [] in
      let rec loop () =
        skip_ws ();
        if peek () <> '"' then fail "expected a name in double quotes";
        let k = parse_string () in
        skip_ws ();
        expect ':';
        let v = parse_value () in
        acc := (k, v) :: !acc;
        skip_ws ();
        match peek () with
        | ',' -> adv (); loop ()
        | '}' -> adv ()
        | _ -> fail "expected , or }"
      in
      loop ();
      make.obj (List.rev !acc))
  in
  let v = parse_value () in
  skip_ws ();
  if !pos <> n then fail "trailing characters";
  v

let itself =
  let number s = Number (float_of_string s) in
  { null = Null; bool = (fun b -> Bool b); number; string = (fun s -> String s); list = (fun l -> List l); obj = (fun o -> Obj o) }

let parse ?(number = itself.number) ?half s = read ?half { itself with number } s

(* letters that stand for themselves, and such that do not, in runs of any length *)
let%fixture text (kinds : int list) =
  let parts = [| "a"; "den 7 "; "\""; "\\"; "\n"; "\r"; "\t"; "\b"; "\012"; "\000"; "\031"; "\127"; "ü"; "🦊"; "/" |] in
  String.concat "" (List.map (fun n -> parts.((n land max_int) mod Array.length parts)) kinds)

let%fixture written = function
  | '"' -> {|\"|} | '\\' -> {|\\|} | '\n' -> {|\n|} | '\r' -> {|\r|} | '\t' -> {|\t|} | '\b' -> {|\b|} | '\012' -> {|\f|}
  | '\000' .. '\031' as c -> Printf.sprintf {|\u%04x|} (Char.code c)
  | c -> String.make 1 c

let%prop "a text is written as its letters are, one after the other, and comes back" = fun (kinds : int list) ->
  let s = text kinds in
  let json = to_string (String s) in
  json = "\"" ^ String.concat "" (List.map written (List.of_seq (String.to_seq s))) ^ "\"" && parse json = String s

let%test "what is read of a text, and where one is wrong" =
  let why s = match parse s with _ -> "" | exception Parse_error why -> why in
  parse {|["", "den", "\u00e4b\/c \ud83e\udd8a.", "a\n"]|} = List [ String ""; String "den"; String "äb/c 🦊."; String "a\n" ]
  && why {|"den|} = "unterminated string at 4, where the text ends"
  && why {|"d\"en|} = "unterminated string at 6, where the text ends"
  && why "\"de\nn\"" = "control character at 4"
  && why {|"de\xn"|} = "bad escape at 5"

(* ---- small accessors used by the codecs ---------------------------------- *)

(* a non-raising parse for the network boundary, where malformed input is expected *)
let parse_opt (s : string) : t option = try Some (parse s) with Parse_error _ -> None

let member (k : string) (j : t) : t option =
  match j with Obj kvs -> List.assoc_opt k kvs | _ -> None

let to_string_opt = function String s -> Some s | _ -> None
let to_list_opt = function List xs -> Some xs | _ -> None
