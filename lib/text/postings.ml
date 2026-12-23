type places = { longest : int; others : (int * int) list }

let once = { longest = 1; others = [] }

let rec join_others a b =
  match (a, b) with
  | [], others | others, [] -> others
  | ((s, n) as first) :: a', ((s', n') as second) :: b' ->
      if s < s' then first :: join_others a' b else if s > s' then second :: join_others a b' else (s, n + n') :: join_others a' b'

let join a b = { longest = a.longest + b.longest; others = join_others a.others b.others }

(* Every word has one of these, and most of them stay small. *)
type writer = { mutable bytes : Bytes.t; mutable length : int; mutable last : int; mutable documents : int }

let writer () = { bytes = Bytes.empty; length = 0; last = 0; documents = 0 }

let restart w ~base =
  w.length <- 0;
  w.last <- base;
  w.documents <- 0

let add_byte w byte =
  if w.length = Bytes.length w.bytes then w.bytes <- Bytes.extend w.bytes 0 (Int.max 7 (w.length + 1));
  Bytes.unsafe_set w.bytes w.length (Char.unsafe_chr byte);
  w.length <- w.length + 1

let rec add_number w n =
  if n < 128 then add_byte w n
  else begin
    add_byte w (n land 127 lor 128);
    add_number w (n lsr 7)
  end

(* A string and how often, if that is less than eight times, and whether another follows. Otherwise the number is behind it. *)
let rec add_others w = function
  | [] -> ()
  | (string, times) :: rest ->
      let few = if times < 8 then times else 0 in
      add_number w ((((string lsl 3) lor few) lsl 1) lor if rest = [] then 0 else 1);
      if few = 0 then add_number w times;
      add_others w rest

(* The distance and whether anything follows, for a document that has it just once. *)
let add w document { longest; others } =
  let is_once = longest = 1 && others = [] in
  add_number w (((document - w.last) lsl 1) lor if is_once then 0 else 1);
  if not is_once then add_number w ((longest lsl 1) lor if others = [] then 0 else 1);
  add_others w others;
  w.last <- document;
  w.documents <- w.documents + 1

let documents w = w.documents
let length w = w.length
let bytes w = w.bytes

type reader = {
  mutable text : string;
  mutable at : int;
  mutable left : int;  (* of the bytes of the list, from [at] on *)
  more : unit -> string;
  upto : int;  (* no document has this number, or a larger one *)
  mutable document : int;
  mutable longest : int;
  mutable others : (int * int) list;
}

let rec byte r =
  if r.at < String.length r.text then begin
    let c = Char.code (String.unsafe_get r.text r.at) in
    r.at <- r.at + 1;
    r.left <- r.left - 1;
    c
  end
  else begin
    r.text <- r.more ();
    r.at <- 0;
    byte r
  end

let rec go_on r shift n =
  if shift > Varint.last_shift then Varint.malformed ();
  let c = byte r in
  let n = n lor ((c land 127) lsl shift) in
  if c < 128 then n else go_on r (shift + 7) n

(* nearly all are one byte *)
let[@inline] number r =
  let at = r.at in
  if at < String.length r.text && String.unsafe_get r.text at < '\128' then begin
    r.at <- at + 1;
    r.left <- r.left - 1;
    Char.code (String.unsafe_get r.text at)
  end
  else go_on r 0 0

let rec read_others r =
  let n = number r in
  let string = n lsr 4 and few = (n lsr 1) land 7 in
  let times = if few = 0 then number r else few in
  (string, times) :: (if n land 1 = 1 then read_others r else [])

let next r =
  if r.left <= 0 then r.document <- max_int
  else begin
    let n = number r in
    r.document <- r.document + (n lsr 1);
    if r.document >= r.upto then Varint.malformed ();
    if r.others != [] then r.others <- [];
    if n land 1 = 0 then r.longest <- 1
    else begin
      let n = number r in
      r.longest <- n lsr 1;
      if n land 1 = 1 then r.others <- read_others r
    end
  end

let reader ~base ~upto ~length ~at text more =
  let r = { text; at; left = length; more; upto; document = base; longest = 0; others = [] } in
  next r;
  r

let skip r document =
  let skipped = ref 0 in
  while r.document < document do
    incr skipped;
    next r
  done;
  !skipped

let document r = r.document
let longest r = r.longest
let others r = r.others
let places ({ longest; others; _ } : reader) = if longest = 1 && others = [] then once else { longest; others }
