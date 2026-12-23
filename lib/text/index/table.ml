type t = Query.Text_index.table = {
  find : string -> string option;
  from : string -> (string * string) Seq.t;
  put : string -> string -> unit;
  remove : string -> unit;
}

let starting t prefix = Seq.take_while (fun (key, _) -> String.starts_with ~prefix key) (t.from prefix)
let clear t prefix = List.iter (fun (key, _) -> t.remove key) (List.of_seq (starting t prefix))

let number n =
  let bytes = Bytes.create 4 in
  Bytes.set_int32_be bytes 0 (Int32.of_int n);
  Bytes.unsafe_to_string bytes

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
