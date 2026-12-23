open Query

type t = {
  order : Order.t;
  settings : Settings.t;
  table : string array;  (* what C reads: the rules, the longer texts, and from [pages] on 256 characters each *)
  in_longer : (int, unit) Hashtbl.t;  (* the characters with which a longer text goes on *)
  goes_on : (int, unit) Hashtbl.t;  (* where one has got to that goes on with a character that is no mark *)
}

let longer = 1
let pages = 2
let so_many = 0x300

(* What is not needed yet. A page says then of each character that it is for OCaml. *)
let no_page = String.make 2048 '\255'
let no_longer = ""

(* what collate.c calls them *)
let shares = 8
let several = 16
let leads = 32
let follows = 64
let mark = 128
let composed = several lor 1
let touchy = several lor 2
let unsure = 255

let is_enough (s : Settings.t) = s.strength <= 3

(* ---- elements ------------------------------------------------------------------ *)

(* What they say on the levels that count, with the weights as they are written, but for a third one with small and capital in it if these have a
   level of their own; [None] if C has no room for one of them. *)
let said t e =
  let { Settings.strength; case_level; case_first; _ } = t.settings in
  let said (primary, weights) =
    let secondary = (if strength = 1 then Elements.common else weights) lsr 16 in
    let tertiary = if case_level then weights land 0xff3f else if strength = 3 then Sort_key.third case_first weights else 0 in
    if primary = 0 && (strength = 1 || (secondary = 0 && tertiary = 0)) then None else Some (primary, secondary, tertiary)
  in
  let all = List.filter_map said (Elements.to_list e) in
  if List.exists (fun (_, _, tertiary) -> tertiary land 255 <> 0) all then None else Some all

let size primary =
  let rec go n rest = if rest land 0xffffffff = 0 then n else go (n + 1) (rest lsl 8) in
  go 0 primary

let write t out ?(known = 0) (primary, secondary, tertiary) =
  Buffer.add_int32_be out (Int32.of_int (if primary = 0 then 0 else Order.moved t.order primary));
  Buffer.add_uint16_be out secondary;
  Buffer.add_uint8 out (tertiary lsr 8);
  Buffer.add_uint8 out (known lor size primary lor if primary <> 0 && Order.compressible primary then shares else 0)

(* ---- a character ----------------------------------------------------------------- *)

let is_mark t c = Order.class_of t.order c > 0
let begins_longer t c = match Order.find t.order c with e when e = Order.unknown -> false | e -> Order.begins_longer e

(* whether a character that is no mark can go on with the last of these *)
let rec can_go_on t parts =
  let rec node at = function [] -> Hashtbl.mem t.goes_on at | c :: rest -> ( match Order.step t.order at c with -1 -> false | next -> node next rest) in
  match parts with [] -> false | c :: rest -> node c rest || can_go_on t rest

(* [parts]: what it is composed of, if a longer text can go on with it. [classes]: the combining classes of its first and its last part, or 0 if
   marks stay where they are. *)
type character = { elements : (int * int * int) list; known : int; parts : int list; classes : int * int }

(* [None] if texts with it are left to OCaml. As many elements as it has bytes have room. A digit has none by itself if a number is sorted by its
   value, which C knows how to do. *)
let character t c =
  let text = let b = Buffer.create 4 in Buffer.add_utf_8_uchar b (Uchar.of_int c); Buffer.contents b in
  let normal = t.settings.normalization and numbers = t.settings.numeric_ordering in
  let parts = let cs, n = Text.characters t.order text in Array.to_list (Array.sub cs 0 n) in
  let is_composed = parts <> [ c ] and first = List.hd parts and last = List.nth parts (List.length parts - 1) in
  let e = Text.elements t.order ~normal ~numbers text and below = Sort_key.variable_below t.settings in
  let left = Sort_key.without_variable e ~below in
  let is_touchy = (is_composed && List.exists (begins_longer t) parts) || Elements.length left < Elements.length e in
  (* what is no letter of its own does not count behind something that does not count *)
  let is_mark_here = is_mark t first || (below > 0 && (Elements.length e = 0 || Elements.primary e 0 = 0)) in
  let goes_on = Hashtbl.mem t.in_longer first and class_of c = if normal then Order.class_of t.order c else 0 in
  let left_out =
    (numbers && List.exists (fun c -> Order.digit t.order c >= 0) parts)
    || (is_composed && can_go_on t parts)
    || (t.settings.backwards && c = 0xfffe)
  in
  let signs =
    [ ((not is_composed) && begins_longer t c, leads); (is_touchy, leads lor touchy); (class_of last > 0, leads); (goes_on, follows); (is_mark_here, mark);
      (is_composed, composed) ]
  in
  let known = List.fold_left (fun known (is, sign) -> if is then known lor sign else known) 0 signs in
  let elements =
    match said t left with
    | _ when numbers && c >= 0x30 && c <= 0x39 -> Some []
    | Some all when List.length all <= String.length text && not left_out -> Some all
    | _ -> None
  in
  Option.map (fun elements -> { elements; known; parts = (if is_composed && goes_on then parts else []); classes = (class_of first, class_of last) }) elements

let page t n =
  let out = Buffer.create 2048 and more = Buffer.create 256 in
  let add c =
    match if Uchar.is_valid c then character t c else None with
    | None -> Buffer.add_string out "\000\000\000\000\000\000\000"; Buffer.add_uint8 out unsure
    | Some { elements = [ ((primary, secondary, _) as element) ]; known; classes = 0, 0; _ }
      when known land several = 0 && primary <> 0 && secondary = Elements.common lsr 16 -> write t out ~known element
    | Some { elements; known; parts; classes = first, last } ->
      List.iteri (fun i part -> Buffer.add_int32_le more (Int32.of_int (if i = 0 then part lor (1 lsl 31) else part))) (List.rev parts);
      Buffer.add_int32_le out (Int32.of_int (2048 + Buffer.length more));
      Buffer.add_uint8 out (List.length elements);
      Buffer.add_uint8 out first;
      Buffer.add_uint8 out last;
      Buffer.add_uint8 out (known lor several);
      List.iter (write t more) elements
  in
  for i = 0 to 255 do add ((256 * n) + i) done;
  Buffer.contents out ^ Buffer.contents more

(* ---- longer texts ------------------------------------------------------------------- *)

(* A table of steps, each with 16 bytes: from where and with which character, to where, and the elements of the text that ends there, if one does. *)
let longer_texts t =
  let steps = Order.steps t.order in
  let rec slots n = if n >= 2 * List.length steps then n else slots (2 * n) in
  let slots = slots 1 in
  let table = Bytes.make (16 * (slots + 1)) '\000' and elements = Buffer.create 8192 and lengths = Hashtbl.create 1024 in
  Bytes.set_int32_le table 0 (Int32.of_int (slots - 1));
  let bytes_of c = Uchar.utf_8_byte_length (Uchar.of_int c) and below = Sort_key.variable_below t.settings in
  let ending next =
    match Order.ending t.order next with
    | e when e = Order.unknown -> 0
    | e -> (
      let e = Order.those_of t.order e in
      match said t e with
      | Some all when List.length all <= Hashtbl.find lengths next && Elements.length (Sort_key.without_variable e ~below) = Elements.length e ->
        let at = slots + slots + 2 + (Buffer.length elements / 8) in
        List.iter (write t elements) all;
        (at lsl 6) lor List.length all
      | _ -> 0xffffffff)
  in
  let add (node, c, next) =
    Hashtbl.replace lengths next (bytes_of c + match Hashtbl.find_opt lengths node with Some n -> n | None -> bytes_of node);
    let rec free i = let at = 16 * (1 + (i land (slots - 1))) in if Bytes.get_int64_le table at = 0L then at else free (i + 1) in
    let at = free ((node * 31) + c) in
    Bytes.set_int64_le table at (Int64.of_int ((node lsl 21) lor c));
    Bytes.set_int32_le table (at + 8) (Int32.of_int next);
    Bytes.set_int32_le table (at + 12) (Int32.of_int (ending next))
  in
  List.iter add steps;
  Bytes.to_string table ^ Buffer.contents elements

(* ---- sort keys -------------------------------------------------------------------------- *)

external collate : string array -> string -> Bytes.t -> int = "burrow_sort_key" [@@noalloc]

(* LONGEST_COLLATED and key_room of collate.h *)
let longest = 1 lsl 18
let room n = (13 * n) + 8

(* What a text needs that is not there yet; [false] if there is nothing. *)
let learn t text =
  let learned = ref false in
  let need i nothing make = if t.table.(i) == nothing then begin t.table.(i) <- make (); learned := true end in
  let rec go i =
    if i < String.length text then begin
      let d = String.get_utf_8_uchar text i in
      let n = Uchar.to_int (Uchar.utf_decode_uchar d) lsr 8 in
      if n < so_many then need (pages + n) no_page (fun () -> page t n);
      go (i + Uchar.utf_decode_length d)
    end
  in
  go 0;
  if not !learned then need longer no_longer (fun () -> longer_texts t);
  !learned

let rec key t make text =
  if String.length text > longest then make text
  else
    let made = Bytes.create (room (String.length text)) in
    match collate t.table text made with
    | -1 -> if learn t text then key t make text else make text
    | size -> Bytes.sub_string made 0 size

let rules (s : Settings.t) =
  let low, middle, high = Sort_key.third_row (if s.case_level then Off else s.case_first) and rules = Bytes.create 7 in
  let cases = if not s.case_level then 0 else if s.case_first = Upper then 2 else 1 in
  List.iteri (Bytes.set_uint8 rules) [ s.strength; Bool.to_int s.backwards; Bool.to_int s.numeric_ordering; cases; low; high; middle - low + 1 ];
  Bytes.to_string rules

let collation order settings : Collation.t =
  let make = Sort_key.make order settings and document = Settings.to_bson settings in
  if not (is_enough settings) then { document; key = make; letters = [||] }
  else begin
    let in_longer = Hashtbl.create 256 and goes_on = Hashtbl.create 256 and table = Array.make (pages + so_many) no_page in
    let t = { order; settings; table; in_longer; goes_on } in
    List.iter (fun (node, c, _) -> Hashtbl.replace in_longer c (); if not (is_mark t c) then Hashtbl.replace goes_on node ()) (Order.steps order);
    table.(0) <- rules settings;
    table.(longer) <- no_longer;
    table.(pages) <- page t 0;
    { document; key = key t make; letters = table }
  end
