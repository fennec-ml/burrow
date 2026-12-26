(* C counts what it puts there. *)
type t = {
  mutable piece : Codec.memory;
  mutable taken : int; (* of its bytes *)
  mutable documents : int;
  mutable weight : int; (* of the documents, without their names *)
  mutable full : (Codec.memory * int) list; (* the pieces before it, the last one first *)
}
[@@warning "-unused-field"]

external piece : int -> Codec.memory = "burrow_gathered_piece"
external free : Codec.memory -> unit = "burrow_gathered_free" [@@noalloc]
external add : t -> Raw.t list -> int -> int -> int = "burrow_gathered_add" [@@noalloc]
external add_shown : t -> Raw.t list -> Shown.t -> int -> int -> int = "burrow_gathered_pick" [@@noalloc]
external add_text : t -> string -> bool = "burrow_gathered_add_text" [@@noalloc]
external address : Codec.memory -> int = "burrow_gathered_address" [@@noalloc]
external copy : Codec.memory -> Bytes.t -> int -> int -> unit = "burrow_gathered_copy" [@@noalloc]

let first = 1 lsl 16
let others = 1 lsl 18

(* the type of a document, and the longest number with the zero behind it *)
let around = 1 + 20 + 1

let create () = { piece = piece first; taken = 0; documents = 0; weight = 0; full = [] }

let grow t size =
  let next = piece (Int.max others (size + around)) in
  if t.taken = 0 then free t.piece else t.full <- (t.piece, t.taken) :: t.full;
  t.piece <- next;
  t.taken <- 0

let has_room t ~bytes size = t.documents = 0 || t.weight + size <= bytes

let rec put t raws ~most ~bytes =
  match (add t raws most bytes, raws) with
  | 0, (raw : Raw.t) :: _ when most > 0 && has_room t ~bytes raw.size -> grow t raw.size; put t raws ~most ~bytes
  | n, _ -> n

let put_text t document ~bytes =
  has_room t ~bytes (String.length document)
  && begin
    if not (add_text t document) then begin grow t (String.length document); ignore (add_text t document) end;
    true
  end

let is_full = -1
let not_here = -2

let rec pick t shown raws ~most ~bytes =
  match (add_shown t raws shown most bytes, raws) with
  | n, (raw : Raw.t) :: _ when n = is_full -> grow t raw.size; pick t shown raws ~most ~bytes
  | n, raw :: _ when n = not_here -> Bool.to_int (put_text t (Shown.encode shown raw) ~bytes)
  | n, _ -> n

let pieces t = List.rev ((t.piece, t.taken) :: t.full)

let array t : Codec.apart =
  let pieces = pieces t in
  { documents = t.documents; size = List.fold_left (fun n (_, taken) -> n + taken) 0 pieces; pieces }

(* Each lies behind its type and its number, which ends with a zero, and begins with its length. *)
let decoded t =
  let byte (piece : Codec.memory) at = Char.code (Bigarray.Array1.get piece at) in
  let rec behind_zero piece at = if byte piece at = 0 then at + 1 else behind_zero piece (at + 1) in
  let length piece at = byte piece at lor (byte piece (at + 1) lsl 8) lor (byte piece (at + 2) lsl 16) lor (byte piece (at + 3) lsl 24) in
  let rec from pieces () =
    match pieces with
    | [] -> Seq.Nil
    | (piece, taken) :: later -> if taken = 0 then begin free piece; from later () end else among piece ~taken later 0 ()
  and among piece ~taken later at () =
    let at = behind_zero piece (at + 1) in
    let size = length piece at in
    let doc = Raw.decode { key = 0; key_size = 0; at = address piece + at; size; sure = true } in
    let next = at + size in
    if next < taken then Seq.Cons (doc, among piece ~taken later next) else begin free piece; Seq.Cons (doc, from later) end
  in
  from (pieces t)

let drop t = free t.piece; List.iter (fun (piece, _) -> free piece) t.full
let give_back (a : Codec.apart) = List.iter (fun (piece, _) -> free piece) a.pieces

let%fixture of_size n = Codec.encode (Bson.doc [ ("t", Binary { subtype = 0; data = String.make n 'x' }) ])

let%test_unit "what was given back is not there any more" =
  let all = create () in
  ignore (put_text all (of_size 10) ~bytes:max_int);
  let array = array all in
  give_back array;
  give_back array;
  List.iter (fun (piece, _) -> Hunt_unit.check_eq "bytes" ~show:string_of_int ~expected:0 ~got:(Bigarray.Array1.dim piece)) array.pieces
