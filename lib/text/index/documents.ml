let at_once = 64
let record_key number = Table.key "d" (number / at_once)
let id_key id = "i" ^ id

(* ---- one document ------------------------------------------------------------------------------------------------------------ *)

(* Most is asked of the longest string, so it comes first, with its place among all of them. Then come the id and the other strings. *)
let encode (id, { Score.each; longest }) =
  let bytes = Buffer.create 32 in
  let string s =
    Varint.add bytes ((Score.length s lsl 1) lor Bool.to_int (Score.is_whole s));
    Varint.add bytes (Score.weight s)
  in
  string each.(longest);
  Varint.add bytes longest;
  Varint.add_string bytes id;
  Array.iteri (fun at s -> if at <> longest then string s) each;
  Buffer.contents bytes

let read_string reader =
  let n = Varint.read reader in
  Score.string_ ~weight:(Varint.read reader) ~length:(n lsr 1) ~whole:(n land 1 = 1)

(* ---- a record of them: where each ends, in four bytes, and then all of them, with nothing for one that is not there ------------ *)

type t = { first : int; text : string }

let table = 4 * at_once
let nothing = String.make table '\000'
let ends t slot = table + Int32.to_int (String.get_int32_le t.text (4 * slot))
let begins t slot = if slot = 0 then table else ends t (slot - 1)
let of_record first text = if String.length text < table then Varint.malformed () else { first; text }

let around (table : Table.t) number =
  let first = number / at_once * at_once in
  Option.fold ~none:{ first; text = nothing } ~some:(of_record first) (table.find (record_key number))

let all (table : Table.t) ~from =
  let of_entry (key, text) = of_record (at_once * Table.to_number key ~at:1) text in
  Seq.map of_entry (Seq.take_while (fun (key, _) -> String.starts_with ~prefix:"d" key) (table.from (record_key from)))

let near table =
  let last = ref (around table 0) in
  fun number ->
    if number / at_once <> !last.first / at_once then last := around table number;
    !last

let first t = t.first

let is_there t number =
  let slot = number - t.first in
  ends t slot > begins t slot

(* A damaged record can say anything. Of 64 documents only few may be asked for, so each is looked at by itself. *)
let reader t number =
  let slot = number - t.first in
  let at = begins t slot and ends = ends t slot in
  if at < table || ends < at || ends > String.length t.text then Varint.malformed ();
  { Varint.text = t.text; at }

let longest t number = read_string (reader t number)

let id t number =
  if not (is_there t number) then None
  else begin
    let reader = reader t number in
    let _ : Score.string_ = read_string reader in
    let _ : int = Varint.read reader in
    Some (Varint.read_string reader)
  end

let strings t number =
  let reader = reader t number and stop = ends t (number - t.first) in
  let longest = read_string reader in
  let place = Varint.read reader in
  let _ : string = Varint.read_string reader in
  let rec from at before =
    if at = place then from (at + 1) (longest :: before)
    else if reader.at < stop then from (at + 1) (read_string reader :: before)
    else if at < place then Varint.malformed ()
    else Array.of_list (List.rev before)
  in
  Score.strings (from 0 [])

(* ---- changing them ------------------------------------------------------------------------------------------------------------- *)

let change (table : Table.t) number edit =
  let t = around table number in
  let document slot = let at = (reader t (t.first + slot)).at in String.sub t.text at (ends t slot - at) in
  let documents = Array.init at_once document in
  edit t.first documents;
  if Array.for_all (String.equal "") documents then table.remove (record_key number)
  else begin
    let bytes = Buffer.create 4096 in
    let write_end sum document =
      let sum = sum + String.length document in
      Buffer.add_int32_le bytes (Int32.of_int sum);
      sum
    in
    let _ : int = Array.fold_left write_end 0 documents in
    Array.iter (Buffer.add_string bytes) documents;
    table.put (record_key number) (Buffer.contents bytes)
  end

let number (table : Table.t) id = Option.map (fun text -> Varint.read { text; at = 0 }) (table.find (id_key id))
let count table = Seq.length (Table.starting table (id_key ""))

let encoded_number n =
  let bytes = Buffer.create 4 in
  Varint.add bytes n;
  Buffer.contents bytes

let rec add (table : Table.t) ~first documents =
  let next = ((first / at_once) + 1) * at_once and rest = ref [] in
  let fill start record =
    let rec go number = function
      | document :: others when number < next ->
        let put ((id, _) as document) =
          record.(number - start) <- encode document;
          table.put (id_key id) (encoded_number number)
        in
        Option.iter put document;
        go (number + 1) others
      | others -> rest := others
    in
    go first documents
  in
  change table first fill;
  if !rest <> [] then add table ~first:next !rest

let remove (table : Table.t) id number =
  change table number (fun start record -> record.(number - start) <- "");
  table.remove (id_key id)
