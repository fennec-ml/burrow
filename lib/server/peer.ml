type doing = { running : Running.t; db : string; command : Bson.t; mutable session : string option }

type t = {
  number : int;
  address : string;
  local : bool;
  reached : string Lazy.t;
  hear : Event.t -> unit;
  stop : exn -> unit;
  mutable account : Account.t option;
  mutable owner : string;
  mutable program : Bson.t option;
  mutable doing : doing option;
  mutable sent : (float * int) option;
}

let numbers = Atomic.make 1
let nobody = Session.owner None

let make ~local ~reached ~hear ~stop address =
  { number = Atomic.fetch_and_add numbers 1; address; local; reached; hear; stop; account = None; owner = nobody; program = None; doing = None; sent = None }

let is t account =
  t.account <- account;
  t.owner <- Session.owner (Option.map (fun (a : Account.t) -> Account.shown ~db:a.db a.name) account)

let does t doing = t.doing <- doing
let is_sent t bytes = t.sent <- Option.map (fun bytes -> (Unix.gettimeofday (), bytes)) bytes

let tell t ?user what =
  let user = match (user, t.account) with None, Some a -> Some (Account.shown ~db:a.db a.name) | user, _ -> user in
  t.hear { at = Unix.gettimeofday (); connection = t.number; peer = t.address; user; what }

let says t program =
  if t.program = None then begin
    t.program <- Some program;
    tell t (Says program)
  end

let ever () = Atomic.get numbers - 1

exception Too_slow

(* a hundred kilobytes a second is little, and so is a minute much *)
let patience bytes = 60. +. (float_of_int bytes /. 100_000.)

let must_go_on t =
  match t.sent with
  | Some (since, bytes) when Unix.gettimeofday () -. since > patience bytes -> t.stop Too_slow
  | _ -> ()
