open Term

(* ---- of an index of hashes ------------------------------------------------------------- *)

(* what MongoDB counts the types with, in the order of {!Bson.type_rank} *)
let number_of_type = [| -1; 5; 10; 15; 20; 25; 30; 35; 40; 45; 47; 50; 60; 65; 127 |]

(* Equal numbers have equal hashes: they are long here, or as near to it as they get. MongoDB makes one mistake with that. *)
let whole v =
  match (Num.to_long v, v) with
  | Some n, _ -> n
  | None, Float 0x1p63 -> Int64.min_int
  | None, _ ->
    let f = Num.to_float v in
    if f > 0. then Int64.max_int else if f < 0. then Int64.min_int else 0L

(* the beginning of an MD5 over types, names and the bytes of BSON *)
let index_key v =
  let b = Buffer.create 64 in
  let int32 n = Buffer.add_int32_le b (Int32.of_int n) in
  let text s = Buffer.add_string b s; Buffer.add_char b '\000' in
  let rec add ?name v =
    Pace.step ();
    int32 number_of_type.(Bson.type_rank v);
    Option.iter text name;
    match (v : Bson.t) with
    | Int _ | Int64 _ | Float _ | Decimal128 _ -> Buffer.add_int64_le b (whole v)
    | String s | Symbol s | Code s -> int32 (String.length s + 1); text s
    | Document d -> List.iter (fun (name, v) -> add ~name v) d; int32 0
    | Array l -> List.iteri (fun i v -> add ~name:(string_of_int i) v) l; int32 0
    | Binary { subtype; data } ->
      let data = Notation.stored subtype data in
      int32 (String.length data);
      Buffer.add_uint8 b subtype;
      Buffer.add_string b data
    | Object_id s -> Buffer.add_string b (Notation.of_hex s)
    | Bool x -> Buffer.add_uint8 b (Bool.to_int x)
    | Date ms -> Buffer.add_int64_le b ms
    | Timestamp { t; i } -> int32 i; int32 t
    | Regex { pattern; options } -> text pattern; text options
    | Code_with_scope (code, scope) -> text code; List.iter (fun (name, v) -> add ~name v) scope; int32 0
    | Null | Min_key | Max_key -> ()
  in
  int32 0;
  add (or_null v);
  String.get_int64_le (Digest.string (Buffer.contents b)) 0

(* ---- SHA-256 ------------------------------------------------------------------------------ *)

let rotate x n = Int32.(logor (shift_right_logical x n) (shift_left x (32 - n)))

(* The first 32 bits behind the point of a root of the first primes. Whoever loads this in a browser waits for what is not lazy. *)
let roots count root =
  let rec is_prime ?(d = 2) n = d * d > n || (n mod d <> 0 && is_prime ~d:(d + 1) n) in
  let fraction n = Int64.(to_int32 (of_float (Float.rem (root (float_of_int n)) 1. *. 0x1p32))) in
  Seq.ints 2 |> Seq.filter is_prime |> Seq.take count |> Seq.map fraction |> Array.of_seq

let begin_with = lazy (roots 8 Float.sqrt)
let of_round = lazy (roots 64 Float.cbrt)

let sha256 s =
  let ( +% ) = Int32.add and ( ^% ) = Int32.logxor and ( &% ) = Int32.logand and shift = Int32.shift_right_logical in
  let size = String.length s in
  (* a bit, zeros and how many bits there were *)
  let blocks = (size + 72) / 64 in
  let padded = Bytes.make (64 * blocks) '\000' in
  Bytes.blit_string s 0 padded 0 size;
  Bytes.set padded size '\x80';
  Bytes.set_int64_be padded ((64 * blocks) - 8) (Int64.of_int (8 * size));
  let sum = Array.copy (Lazy.force begin_with) and of_round = Lazy.force of_round and words = Array.make 64 0l in
  for block = 0 to blocks - 1 do
    for i = 0 to 63 do
      words.(i) <-
        (if i < 16 then Bytes.get_int32_be padded ((64 * block) + (4 * i))
         else
           let a = words.(i - 15) and b = words.(i - 2) in
           words.(i - 16) +% words.(i - 7) +% (rotate a 7 ^% rotate a 18 ^% shift a 3) +% (rotate b 17 ^% rotate b 19 ^% shift b 10))
    done;
    let v = Array.copy sum in
    for i = 0 to 63 do
      let a = v.(0) and e = v.(4) in
      let chosen = (e &% v.(5)) ^% (Int32.lognot e &% v.(6)) and most = (a &% v.(1)) ^% (a &% v.(2)) ^% (v.(1) &% v.(2)) in
      let mixed = v.(7) +% (rotate e 6 ^% rotate e 11 ^% rotate e 25) +% chosen +% of_round.(i) +% words.(i) in
      Array.blit v 0 v 1 7;
      v.(4) <- v.(4) +% mixed;
      v.(0) <- mixed +% (rotate a 2 ^% rotate a 13 ^% rotate a 22) +% most
    done;
    Array.iteri (fun i x -> sum.(i) <- sum.(i) +% x) v
  done;
  let b = Buffer.create 32 in
  Array.iter (Buffer.add_int32_be b) sum;
  Buffer.contents b

(* ---- XXH64 --------------------------------------------------------------------------------- *)

let xxh64 s =
  let ( +% ) = Int64.add and ( *% ) = Int64.mul and ( ^% ) = Int64.logxor in
  let rotate x n = Int64.(logor (shift_left x n) (shift_right_logical x (64 - n))) in
  let p1 = 0x9E3779B185EBCA87L and p2 = 0xC2B2AE3D27D4EB4FL and p3 = 0x165667B19E3779F9L and p4 = 0x85EBCA77C2B2AE63L and p5 = 0x27D4EB2F165667C5L in
  let round sum word = rotate (sum +% (word *% p2)) 31 *% p1 in
  let size = String.length s in
  let words = size / 32 * 4 in
  let start =
    if words = 0 then p5
    else begin
      let lanes = [| p1 +% p2; p2; 0L; Int64.neg p1 |] in
      for i = 0 to words - 1 do lanes.(i mod 4) <- round lanes.(i mod 4) (String.get_int64_le s (8 * i)) done;
      let joined = rotate lanes.(0) 1 +% rotate lanes.(1) 7 +% rotate lanes.(2) 12 +% rotate lanes.(3) 18 in
      Array.fold_left (fun sum lane -> ((sum ^% round 0L lane) *% p1) +% p4) joined lanes
    end
  in
  let rec rest sum at =
    match size - at with
    | 0 -> sum
    | n when n >= 8 -> rest ((rotate (sum ^% round 0L (String.get_int64_le s at)) 27 *% p1) +% p4) (at + 8)
    | n when n >= 4 ->
      let word = Int64.logand (Int64.of_int32 (String.get_int32_le s at)) 0xffffffffL in
      rest ((rotate (sum ^% (word *% p1)) 23 *% p2) +% p3) (at + 4)
    | _ -> rest (rotate (sum ^% (Int64.of_int (Char.code s.[at]) *% p5)) 11 *% p1) (at + 1)
  in
  let mixed sum n = sum ^% Int64.shift_right_logical sum n in
  let sum = rest (start +% Int64.of_int size) (8 * words) in
  let b = Bytes.create 8 in
  Bytes.set_int64_be b 0 (mixed (mixed (mixed sum 33 *% p2) 29 *% p3) 32);
  Bytes.to_string b

(* ---- operators -------------------------------------------------------------------------------- *)

let hash answer c =
  let parts = named c ~not_object:9 ~unknown:9 [ "input"; "algorithm" ] in
  let input = need c 9 "input" parts in
  let algorithm = need c 9 "algorithm" parts in
  let hashed bytes env =
    match value env algorithm with
    | String "md5" -> answer (Digest.string bytes)
    | String "sha256" -> answer (sha256 bytes)
    | String "xxh64" -> answer (xxh64 bytes)
    | v -> needs (match v with String _ -> 10754002 | _ -> 10754001) c.op "'md5', 'sha256' or 'xxh64' as 'algorithm'" v
  in
  Computed
    (fun env ->
      match value env input with
      | String s when Text.is_valid s -> hashed s env
      | Binary { subtype; data } -> hashed (Notation.stored subtype data) env
      | v when nothing v -> Null
      | v -> needs 10754000 c.op "a string in UTF-8 or binary data" v)

let find : string -> (call -> t) option = function
  | "$toHashedIndexKey" -> Some (fun c -> let e = build (late c) c.arg in Computed (fun env -> Int64 (index_key (value env e))))
  | "$hash" -> Some (hash (fun data -> Binary { subtype = 0; data }))
  | "$hexHash" -> Some (hash (fun data -> str (Notation.hex data)))
  | _ -> None
