open Refused
open Term
open Notation

(* ---- vectors as binary data --------------------------------------------------------------

   A byte for the kind of the numbers, one for how many bits at the end are not used, and the numbers. *)

let subtype = 9
let small_ints = "\x03" and bits = "\x10" and floats = "\x27"

let of_list ~big_endian l =
  let bit : Bson.t -> bool option = function Bool b -> Some b | Int 0 -> Some false | Int 1 -> Some true | _ -> None in
  let is_small : Bson.t -> bool = function Int n -> n >= -128 && n <= 127 | Float f -> Float.is_integer f && f >= -128. && f <= 127. | _ -> false in
  if not (List.for_all (function Bson.Bool _ | Float _ -> true | v -> is_small v) l) then unfit ();
  let numbers kind write = kind ^ "\000" ^ String.concat "" (List.map write l) in
  let number code : Bson.t -> float = function Bool _ as v -> needs code "a vector" "numbers next to numbers" v | v -> Num.to_float v in
  if List.for_all (fun v -> bit v <> None) l then begin
    let size = (List.length l + 7) / 8 in
    let packed = Bytes.make size '\000' in
    List.iteri (fun i v -> if bit v = Some true then Bytes.set_uint8 packed (i / 8) (Bytes.get_uint8 packed (i / 8) lor (0x80 lsr (i mod 8)))) l;
    Printf.sprintf "%s%c%s" bits (Char.chr ((8 * size) - List.length l)) (Bytes.to_string packed)
  end
  else if List.for_all (function Bson.Bool _ -> true | v -> is_small v) l then
    numbers small_ints (fun v -> bytes_of_long ~big_endian 1 (Int64.of_float (number 16003 v)))
  else numbers floats (fun v -> bytes_of_long ~big_endian 4 (Int64.of_int32 (Int32.bits_of_float (number 16005 v))))

let to_list ~big_endian data =
  let size = String.length data - 2 in
  let every width read = List.init (size / width) (fun i -> read (long_of_bytes ~big_endian (String.sub data (2 + (i * width)) width))) in
  let broken code = refuse code "this binary data is no vector" in
  if data = "" then []
  else if size < 0 then broken 10506601
  else begin
    let kind = String.sub data 0 1 and unused = Char.code data.[1] in
    if not (List.mem kind [ small_ints; bits; floats ]) then broken 10506600;
    if unused > if kind = bits then 7 else 0 then broken 10506606;
    if kind = small_ints then every 1 (fun n -> int (Int64.to_int n))
    else if kind = bits then List.init (max 0 ((8 * size) - unused)) (fun i -> bool (Char.code data.[2 + (i / 8)] land (0x80 lsr (i mod 8)) <> 0))
    else if size mod 4 <> 0 then broken 10506602
    else every 4 (fun n -> Bson.Float (Int32.float_of_bits (Int64.to_int32 n)))
  end

(* ---- how near they are -------------------------------------------------------------------- *)

(* On an ARM processor MongoDB multiplies and adds in one step, so the last digit of its sums is not the same everywhere. *)
let sum f a b = List.fold_left2 (fun sum x y -> sum +. f x y) 0. a b
let dot = sum ( *. )
let distance a b = Float.sqrt (sum (fun x y -> (x -. y) *. (x -. y)) a b)
let cosine a b = match Float.sqrt (dot a a) *. Float.sqrt (dot b b) with 0. -> 0. | sizes -> dot a b /. sizes

(* [score] makes a number of it that is larger the nearer they are, and from 0 to 1 if both have the length 1 *)
let similarity measure score c =
  let vectors, scored =
    match c.arg with
    | Array l -> (l, false)
    | Document d ->
      List.fold_left
        (fun (vectors, scored) (name, (e : Bson.t)) ->
          match (name, e) with
          | "vectors", Array l -> (l, scored)
          | "vectors", _ -> needs 10413205 c.op "an array as 'vectors'" e
          | "score", Bool scored -> (vectors, scored)
          | "score", _ -> needs 10413206 c.op "a bool as 'score'" e
          | _ -> refuse 10413207 "%s has no '%s'" c.op name)
        ([], false) d
    | v -> needs 10413208 c.op "an object or an array" v
  in
  let elements = function
    | Bson.Array l -> l
    | Binary { subtype = 9; data } -> to_list ~big_endian:false data
    | v -> needs 10413200 c.op "vectors" v
  in
  let number code = function
    | Bson.Bool b -> if b then 1. else 0.
    | v -> if Num.is_number v then Num.to_float v else needs code c.op "numbers in its vectors" v
  in
  match List.map (build (late c)) vectors with
  | [ a; b ] ->
    Computed
      (fun env ->
        let a = value env a in
        let b = value env b in
        if nothing a || nothing b then Null
        else
          let a = elements a in
          let b = elements b in
          if List.compare_lengths a b <> 0 then refuse 10413202 "%s needs vectors of the same length" c.op;
          let a = List.map (number 10413203) a in
          let near = measure a (List.map (number 10413204) b) in
          Float (if scored then score near else near))
  | _ -> refuse 10413209 "%s requires exactly two vectors" c.op

let find : string -> (call -> t) option = function
  | "$similarityCosine" -> Some (similarity cosine (fun x -> (1. +. x) /. 2.))
  | "$similarityDotProduct" -> Some (similarity dot (fun x -> (1. +. x) /. 2.))
  | "$similarityEuclidean" -> Some (similarity distance (fun x -> 1. /. (1. +. x)))
  | _ -> None
