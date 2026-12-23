type t = {
  insert : int Atomic.t;
  query : int Atomic.t;
  update : int Atomic.t;
  delete : int Atomic.t;
  getmore : int Atomic.t;
  command : int Atomic.t;
  (* the connections are all in one domain *)
  mutable requests : int;
  mutable bytes_in : int;
  mutable bytes_out : int;
  mutable refusals : int;
}

type kind = Insert | Query | Update | Delete | Getmore | Command

let create () =
  let zero () = Atomic.make 0 in
  { insert = zero (); query = zero (); update = zero (); delete = zero (); getmore = zero (); command = zero (); requests = 0; bytes_in = 0; bytes_out = 0;
    refusals = 0 }

let add t kind n =
  let of_kind =
    match kind with Insert -> t.insert | Query -> t.query | Update -> t.update | Delete -> t.delete | Getmore -> t.getmore | Command -> t.command
  in
  ignore (Atomic.fetch_and_add of_kind n)

let received t bytes =
  t.requests <- t.requests + 1;
  t.bytes_in <- t.bytes_in + bytes

let sent t bytes = t.bytes_out <- t.bytes_out + bytes
let refused t = t.refusals <- t.refusals + 1

let bson t =
  let n name a = (name, Bson.Int (Atomic.get a)) in
  Bson.doc [ n "insert" t.insert; n "query" t.query; n "update" t.update; n "delete" t.delete; n "getmore" t.getmore; n "command" t.command ]

let long n = Bson.Int64 (Int64.of_int n)

let traffic t =
  Bson.doc
    [ ("bytesIn", long t.bytes_in); ("bytesOut", long t.bytes_out); ("physicalBytesIn", long t.bytes_in); ("physicalBytesOut", long t.bytes_out);
      ("numRequests", long t.requests) ]

let asserts t = Bson.doc (List.map (fun name -> (name, Bson.Int (if name = "user" then t.refusals else 0))) [ "regular"; "warning"; "msg"; "user"; "tripwire"; "rollovers" ])
