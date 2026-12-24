open Query

(* The last six bits of the first byte say how long the id is, or with 63 that two more bytes do. Its first bit is a one if the document has several entries,
   and the second one if its fields lie in another order than in the key. Then a number says in which: of each field, how many of those behind it in the
   key come before it in the document, all in one, with as many bytes as it needs for so many fields: one for five, two for eight, eight for twenty. For
   more than that there is the bit alone, always, and nobody knows.

   Then come the id and each field with two bits, four of them to a byte, the first ones lowest. The zeros at the end are left out:

   - 0 is a field that is not there, a number of 32 bits, a double that is no such number, and whatever has a type of its own
   - 1 is null, a double that a number of 32 bits could be, and a whole number of 64 bits that has no room in 32
   - 2 is one of 64 bits that has
   - 3 means that only the document can say it: of a decimal, of objects, arrays and what is in them, of a text as a collation has it, and of an _id that
     comes behind one of the fields

   An index on [$**] says it of the id alone, and so does one of more fields than have room in a number. One of the rows of documents says nothing but how
   long the id is: the same value of two rows has one entry. *)

type ids = Numbers | Own | Collated | Rows

let longest_id = 500
let long_id = 63
let moved = 64
let several_entries = 128
let only_the_document = 3
let most_said = 30
let most_in_order = 20

let is_int32 f = f >= -2147483648. && f <= 2147483647. && Float.trunc f = f
let is_minus_zero f = f = 0. && Float.sign_bit f
let is_other_nan f = Float.is_nan f && not (Int64.equal (Int64.bits_of_float f) 0x7ff8_0000_0000_0000L)

let which ~collated : Bson.t -> int = function
  | Null -> 1
  | Int n -> if Bson.is_int32 n then 0 else 1
  | Int64 n -> if Int64.equal n (Int64.of_int32 (Int64.to_int32 n)) then 2 else 1
  | Float f -> if is_minus_zero f || is_other_nan f then only_the_document else Bool.to_int (is_int32 f)
  | String _ -> if collated then only_the_document else 0
  | Binary { subtype; _ } -> if subtype = 2 then only_the_document else 0
  | Object_id _ | Bool _ | Date _ | Timestamp _ | Min_key | Max_key -> 0
  | Decimal128 _ | Symbol _ | Document _ | Array _ | Regex _ | Code _ | Code_with_scope _ -> only_the_document

(* What is at the path, or the array on the way there, and at which place: the number of the field, from the first of these on, and then that in the
   document which it is. *)
let rec find (path : Path.t) n : (string * Bson.t) list -> (Bson.t * int list) option = function
  | [] -> None
  | (name, _) :: rest when not (Bson.same_name name path.name) -> find path (n + 1) rest
  | (_, v) :: _ -> (
    match (path.rest, v) with
    | Some path, Document fields -> ( match find path 0 fields with Some (v, place) -> Some (v, n :: place) | None -> None)
    | None, _ | _, Array _ -> Some (v, [ n ])
    | Some _, _ -> None)

let path_of_id = Path.parse "_id"

let which_id ids ~id places fields =
  let is_first place = List.for_all (function Some (_, first :: _) -> place <= first | _ -> true) places in
  match if ids = Numbers || String.length id >= longest_id then None else find path_of_id 0 fields with
  | Some (v, [ place ]) when is_first place -> which ~collated:(ids = Collated) v
  | _ -> only_the_document

let rec is_before (a : int list) (b : int list) =
  match (a, b) with x :: a, y :: b -> x < y || (x = y && is_before a b) | [], _ :: _ -> true | _, [] -> false

let rec count_before place n = function
  | [] -> n
  | Some (_, other) :: behind -> count_before place (if is_before other place then n + 1 else n) behind
  | None :: behind -> count_before place n behind

let rec order left number = function
  | [] -> number
  | place :: behind ->
    let n = match place with Some (_, place) -> count_before place 0 behind | None -> 0 in
    order (left - 1) ((number * left) + n) behind

let rec bytes_in n = if n = 0 then 0 else 1 + bytes_in (n lsr 8)
let rec orders n = if n < 2 then 1 else n * orders (n - 1)
let room = Array.init (most_in_order + 1) (fun n -> bytes_in (orders n - 1))

let rec bits_of ~collated ~cut = function
  | [] -> 0
  | place :: rest ->
    let it = if cut then only_the_document else match place with Some (v, _) -> which ~collated v | None -> 0 in
    it lor (bits_of ~collated ~cut rest lsl 2)

(* nearly always there is no more *)
let single_bytes = Array.init 256 (fun n -> String.make 1 (Char.chr n))

let of_rows ~id =
  let size = String.length id in
  if size < long_id then single_bytes.(size lor several_entries)
  else begin
    let b = Bytes.create 3 in
    Bytes.set_uint8 b 0 (long_id lor several_entries);
    Bytes.set_uint16_be b 1 size;
    Bytes.unsafe_to_string b
  end

let of_values (spec : Key.spec) ids ~id ~several ~cut doc =
  let said = if spec.kind = Wildcard || List.compare_length_with spec.fields most_said > 0 then [] else spec.fields in
  let doc = Bson.fields doc in
  let places = List.map (fun (f : Key.field) -> find f.path 0 doc) said in
  let size = String.length id and n = List.length said in
  let order = if n > most_in_order then 0 else order n 0 places in
  let is_moved = order > 0 || n > most_in_order in
  let bits = which_id ids ~id places doc lor (bits_of ~collated:(Option.is_some spec.collation) ~cut places lsl 2) in
  let first = Int.min size long_id lor (if is_moved then moved else 0) lor if several then several_entries else 0 in
  if size < long_id && order = 0 && bits = 0 then single_bytes.(first)
  else begin
    let behind_id = if size < long_id then 1 else 3 in
    let start = if order > 0 then behind_id + room.(n) else behind_id in
    let b = Bytes.create (start + bytes_in bits) in
    let rec put number from upto = if from < upto then begin Bytes.set_uint8 b from (number land 255); put (number lsr 8) (from + 1) upto end in
    Bytes.set_uint8 b 0 first;
    if size >= long_id then Bytes.set_uint16_be b 1 size;
    put order behind_id start;
    put bits start (Bytes.length b);
    Bytes.unsafe_to_string b
  end

let of_document spec ids ~id ~several ~cut doc = if ids = Rows then of_rows ~id else of_values spec ids ~id ~several ~cut doc

let id ~key s =
  let has = String.length s and all = String.length key in
  let size = if has = 0 then 0 else match Char.code s.[0] land long_id with 63 -> if has < 3 then 0 else String.get_uint16_be s 1 | size -> size in
  if size = 0 || size > all then None else Some (String.sub key (all - size) size)
