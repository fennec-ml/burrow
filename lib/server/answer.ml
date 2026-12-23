open Burrow
open Query

type t = (string * Codec.part) list

let value name v : string * Codec.part = (name, Value v)
let values fields : t = List.map (fun (name, v) -> value name v) fields

type error = { code : int; why : string; more : (string * Bson.t) list }

exception Failed of error

let error = function
  | Failed e -> Some e
  | Refused.Refused (code, why) -> Some { code; why; more = [] }
  | Invalid_argument why -> Some { code = 2; why; more = [] }
  | Databases.Invalid_name name -> Some { code = 73; why = Printf.sprintf "Invalid database name: '%s'" name; more = [] }
  | Store.Full_disk -> Some { code = 14031; why = "the disk is full"; more = [] }
  | Engine.Closed -> Some { code = 91; why = "the database is closed"; more = [] }
  | _ -> None

let fields e : (string * Bson.t) list = ("code", Bson.Int e.code) :: ("errmsg", String e.why) :: e.more

let refused ?(labels = []) e =
  let labels = if labels = [] then [] else [ ("errorLabels", Bson.Array (List.map Bson.str labels)) ] in
  values (labels @ [ ("ok", Bson.Float 0.); ("errmsg", String e.why); ("code", Int e.code); ("codeName", String (Codes.name e.code)) ] @ e.more)

let has_errors (t : t) =
  List.exists (function "writeErrors", _ -> true | "nErrors", Codec.Value (Bson.Int n) -> n > 0 | _ -> false) t

(* With this a driver begins a transaction again by itself. *)
let transient = "TransientTransactionError"
let conflict why = raise (Failed { code = 112; why; more = [] })
let passes e = List.mem e.code [ 24; 91; 112; 246; 251; 290 ]
let now () = Bson.Date (Int64.of_float (Unix.gettimeofday () *. 1000.))
