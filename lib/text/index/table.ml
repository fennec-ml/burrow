type t = {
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
