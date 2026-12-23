type t = { insert : int Atomic.t; query : int Atomic.t; update : int Atomic.t; delete : int Atomic.t; getmore : int Atomic.t; command : int Atomic.t }
type kind = Insert | Query | Update | Delete | Getmore | Command

let create () =
  let zero () = Atomic.make 0 in
  { insert = zero (); query = zero (); update = zero (); delete = zero (); getmore = zero (); command = zero () }

let add t kind n =
  let of_kind =
    match kind with Insert -> t.insert | Query -> t.query | Update -> t.update | Delete -> t.delete | Getmore -> t.getmore | Command -> t.command
  in
  ignore (Atomic.fetch_and_add of_kind n)

let bson t =
  let n name a = (name, Bson.Int (Atomic.get a)) in
  Bson.doc [ n "insert" t.insert; n "query" t.query; n "update" t.update; n "delete" t.delete; n "getmore" t.getmore; n "command" t.command ]
