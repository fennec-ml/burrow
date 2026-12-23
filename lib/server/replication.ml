type range = { floor : int64; last : int64 }

let ask client ~db ~limit ~from_lsn = Client.run client ~db [ ("burrowOplog", Int 1); ("fromLsn", Int64 from_lsn); ("limit", Int limit) ]

let pull client ~db ?(limit = 1000) ~from_lsn () =
  List.map (fun entry -> Burrow.Oplog.decode (Codec.encode entry)) (Option.value ~default:[] (Bson.get_list (ask client ~db ~limit ~from_lsn) "entries"))

let range client ~db =
  let answer = ask client ~db ~limit:0 ~from_lsn:0L in
  let number name = match Bson.get answer name with Some (Int64 n) -> n | Some (Int n) -> Int64.of_int n | _ -> 0L in
  { floor = number "floor"; last = number "last" }
