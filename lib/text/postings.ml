type places = (int * int) list

let rec join (a : places) (b : places) =
  match (a, b) with
  | [], places | places, [] -> places
  | ((s, n) as first) :: a', ((s', n') as second) :: b' -> if s < s' then first :: join a' b else if s > s' then second :: join a b' else (s, n + n') :: join a' b'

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
let rec add_places w = function
  | [] -> ()
  | (string, times) :: rest ->
      let few = if times < 8 then times else 0 in
      add_number w ((((string lsl 3) lor few) lsl 1) lor if rest = [] then 0 else 1);
      if few = 0 then add_number w times;
      add_places w rest

let add w document places =
  add_number w (((document - w.last) lsl 1) lor if places = [] then 0 else 1);
  add_places w places;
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
  mutable document : int;
  mutable places : places;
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

let rec number r shift n =
  let c = byte r in
  let n = n lor ((c land 127) lsl shift) in
  if c < 128 then n else number r (shift + 7) n

let rec read_places r =
  let n = number r 0 0 in
  let string = n lsr 4 and few = (n lsr 1) land 7 in
  let times = if few = 0 then number r 0 0 else few in
  (string, times) :: (if n land 1 = 1 then read_places r else [])

let next r =
  if r.left = 0 then r.document <- max_int
  else begin
    let n = number r 0 0 in
    r.document <- r.document + (n lsr 1);
    if n land 1 = 1 then r.places <- read_places r else r.places <- []
  end

let reader ~base ~length ~at text more =
  let r = { text; at; left = length; more; document = base; places = [] } in
  next r;
  r

let document r = r.document
let places r = r.places
