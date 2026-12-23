type doing = { running : Running.t; db : string; command : Bson.t; mutable session : string option }

type t = {
  number : int;
  address : string;
  reached : string Lazy.t;
  hear : Event.t -> unit;
  stop : exn -> unit;
  mutable user : string option;
  mutable roles : Role.t list;
  mutable owner : string;
  mutable program : Bson.t option;
  mutable doing : doing option;
  mutable sent : (float * int) option;
}

let numbers = Atomic.make 1
let nobody = Session.owner None

let make ~reached ~hear ~stop address =
  { number = Atomic.fetch_and_add numbers 1; address; reached; hear; stop; user = None; roles = []; owner = nobody; program = None; doing = None; sent = None }

let is t user roles =
  t.user <- user;
  t.roles <- roles;
  t.owner <- Session.owner user

let says t program = if t.program = None then t.program <- Some program
let does t doing = t.doing <- doing
let is_sent t bytes = t.sent <- Option.map (fun bytes -> (Unix.gettimeofday (), bytes)) bytes
let tell t ?user what = t.hear { at = Unix.gettimeofday (); peer = t.address; user = (if user = None then t.user else user); what }
let may t ~write ~db = t.user = None || List.exists (Role.allows ~write ~db) t.roles
let ever () = Atomic.get numbers - 1

exception Too_slow

(* a hundred kilobytes a second is little, and so is a minute much *)
let patience bytes = 60. +. (float_of_int bytes /. 100_000.)

let must_go_on t =
  match t.sent with
  | Some (since, bytes) when Unix.gettimeofday () -. since > patience bytes -> t.stop Too_slow
  | _ -> ()
