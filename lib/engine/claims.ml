type owner = { over : unit Eio.Promise.t; tell : unit Eio.Promise.u; mutable has : string list }
type t = { lock : Mutex.t; holders : (string, owner) Hashtbl.t; number : int Atomic.t }

exception Held of owner

let none () = { lock = Mutex.create (); holders = Hashtbl.create ~random:true 16; number = Atomic.make 0 }
let owner () = let over, tell = Eio.Promise.create () in { over; tell; has = [] }
let document (c : Catalog.collection) key = String.concat "" [ "d"; c.uuid; key ]
let value (c : Catalog.collection) (index : Catalog.index) key = String.concat "" [ "v"; c.uuid; index.spec.name; "\000"; key ]
let is_empty t = Atomic.get t.number = 0
let holder t what = Mutex.protect t.lock (fun () -> Hashtbl.find_opt t.holders what)

let claim t owner what =
  Mutex.protect t.lock (fun () ->
      match Hashtbl.find_opt t.holders what with
      | Some other -> if other == owner then `Own else `Taken
      | None ->
        Hashtbl.add t.holders what owner;
        owner.has <- what :: owner.has;
        Atomic.incr t.number;
        `New)

let release t owner =
  Mutex.protect t.lock (fun () ->
      List.iter (fun what -> Hashtbl.remove t.holders what; Atomic.decr t.number) owner.has;
      owner.has <- [];
      (* it keeps the room that it once needed *)
      if is_empty t then Hashtbl.reset t.holders);
  ignore (Eio.Promise.try_resolve owner.tell ())

let await owner = Waiting.await owner.over
