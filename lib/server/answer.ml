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

let label = function [] -> [] | l -> [ ("errorLabels", Bson.Array (List.map Bson.str l)) ]
let labels l = values (label l)
let labelled l e = { e with more = label l @ e.more }
let refused e = values ([ ("ok", Bson.Float 0.); ("errmsg", String e.why); ("code", Int e.code); ("codeName", String (Codes.name e.code)) ] @ e.more)

let has_errors (t : t) =
  List.exists (function "writeErrors", _ -> true | "nErrors", Codec.Value (Bson.Int n) -> n > 0 | _ -> false) t

let conflict why = raise (Failed { code = 112; why; more = [] })
let now () = Bson.Date (Int64.of_float (Unix.gettimeofday () *. 1000.))
let time (t, i) = Bson.Timestamp { t; i }
