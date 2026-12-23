let at_once = 256
let record_key number = "d" ^ Table.number (number / at_once)
let id_key id = "i" ^ id

(* ---- a record: for each document its length in bytes, zero if it was removed, its id and a number for each string ------------ *)

let encode (id, strings) =
  let bytes = Buffer.create 32 in
  Varint.add_string bytes id;
  let string { Score.weight; length; whole } =
    Varint.add bytes ((length lsl 1) lor Bool.to_int whole);
    Varint.add bytes weight
  in
  Array.iter string strings;
  Buffer.contents bytes

type t = { first : int; text : string; places : int array  (* where each begins, and at the end where the next would *) }

let of_text first text =
  let reader = { Varint.text; at = 0 } in
  let rec go places =
    let places = reader.at :: places in
    if reader.at = String.length text then Array.of_list (List.rev places)
    else begin
      let length = Varint.read reader in
      reader.at <- reader.at + length;
      go places
    end
  in
  { first; text; places = go [] }

let around (table : Table.t) number = of_text (number / at_once * at_once) (Option.value ~default:"" (table.find (record_key number)))
let first t = t.first

let near table =
  let last = ref (around table 0) in
  fun number ->
    if number / at_once <> !last.first / at_once then last := around table number;
    !last

(* at what follows the length *)
let reader t number =
  let slot = number - t.first in
  if slot + 1 >= Array.length t.places || t.places.(slot + 1) = t.places.(slot) + 1 then None
  else begin
    let reader = { Varint.text = t.text; at = t.places.(slot) } in
    ignore (Varint.read reader);
    Some reader
  end

let is_there t number = reader t number <> None
let id t number = Option.map Varint.read_string (reader t number)

let strings t number =
  match reader t number with
  | None -> [||]
  | Some reader ->
      let length = Varint.read reader in
      reader.at <- reader.at + length;
      let stop = t.places.(number - t.first + 1) in
      let rec go strings =
        if reader.at = stop then Array.of_list (List.rev strings)
        else
          let n = Varint.read reader in
          let weight = Varint.read reader in
          go ({ Score.weight; length = n lsr 1; whole = n land 1 = 1 } :: strings)
      in
      go []

(* ---- changing them ------------------------------------------------------------------------------------------------------------- *)

let number (table : Table.t) id = Option.map (fun text -> Varint.read { text; at = 0 }) (table.find (id_key id))
let count table = Seq.length (Table.starting table (id_key ""))

let encoded_number n =
  let bytes = Buffer.create 4 in
  Varint.add bytes n;
  Buffer.contents bytes

(* one that is not there after all is like one that was removed *)
let rec add (table : Table.t) ~first documents =
  let record = around table first in
  let bytes = Buffer.create 4096 in
  Buffer.add_string bytes record.text;
  let rec fill number = function
    | document :: rest when number < record.first + at_once ->
        Varint.add_string bytes (Option.fold ~none:"" ~some:encode document);
        Option.iter (fun (id, _) -> table.put (id_key id) (encoded_number number)) document;
        fill (number + 1) rest
    | rest -> (number, rest)
  in
  let next, rest = fill first documents in
  table.put (record_key first) (Buffer.contents bytes);
  if rest <> [] then add table ~first:next rest

(* a full record of nothing but removed ones is worth nothing *)
let remove (table : Table.t) id number =
  let { first; text; places } = around table number in
  let from = places.(number - first) and next = places.(number - first + 1) in
  let left = String.sub text 0 from ^ "\000" ^ String.sub text next (String.length text - next) in
  table.remove (id_key id);
  if left = String.make at_once '\000' then table.remove (record_key number) else table.put (record_key number) left
