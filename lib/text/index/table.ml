type t = Query.Text_index.table = {
  find : string -> string option;
  from : string -> (string * string) Seq.t;
  put : string -> string -> unit;
  remove : string -> unit;
}

let starting t prefix = Seq.take_while (fun (key, _) -> String.starts_with ~prefix key) (t.from prefix)

let remove_some t prefix ~most =
  let some = List.of_seq (Seq.map fst (Seq.take most (starting t prefix))) in
  List.iter t.remove some;
  List.length some

let number n =
  let bytes = Bytes.create 8 in
  Bytes.set_int64_be bytes 0 (Int64.of_int n);
  Bytes.sub_string bytes 2 6

let to_number text ~at =
  if String.length text <> at + 6 then Varint.malformed ();
  let two at = String.get_uint16_be text at in
  (two at lsl 32) lor (two (at + 2) lsl 16) lor two (at + 4)

(* ---- in memory ----------------------------------------------------------------------------------- *)

module Map = Map.Make (String)

let rec memory entries : Query.Text_index.memory =
  let read entries =
    { find = (fun key -> Map.find_opt key !entries);
      from = (fun key -> Map.to_seq_from key !entries);
      put = (fun key value -> entries := Map.add key value !entries);
      remove = (fun key -> entries := Map.remove key !entries) }
  in
  let edited edit =
    let entries = ref entries in
    edit (read entries);
    memory !entries
  in
  { table = read (ref entries); edited }

let in_memory = memory Map.empty
