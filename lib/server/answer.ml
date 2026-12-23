open Burrow
open Query

type t = (string * Codec.part) list

let value name v : string * Codec.part = (name, Value v)
let values fields : t = List.map (fun (name, v) -> value name v) fields

(* ---- what it says ----------------------------------------------------------------------------------------- *)

let found name (t : t) = match List.assoc_opt name t with Some (Value v) -> Some v | _ -> None
let number name t = match found name t with Some (Bson.Int n) -> n | _ -> 0

let is_refused t = match found "ok" t with Some (Float 0.) -> true | _ -> false

let returned ~name (t : t) =
  match (name, List.assoc_opt "cursor" t) with
  | ("find" | "aggregate" | "getMore" | "bulkWrite"), Some (Parts ((_, Raws batch) :: _)) -> Some (List.length batch)
  | ("find" | "aggregate" | "getMore" | "bulkWrite"), Some (Parts ((_, Apart batch) :: _)) -> Some batch.documents
  | "distinct", _ -> ( match found "values" t with Some (Array l) -> Some (List.length l) | _ -> None)
  | "count", _ -> Some 1
  | ("findAndModify" | "findandmodify"), _ -> Some (if found "value" t = Some Null then 0 else 1)
  | _ -> None

(* ---- what is not in the heap ------------------------------------------------------------------------------- *)

let give_back (t : t) = List.iter (function _, Codec.Parts ((_, Apart batch) :: _) -> Burrow.Gathered.give_back batch | _ -> ()) t

(* ---- errors ------------------------------------------------------------------------------------------------ *)

type error = { code : int; why : string; more : (string * Bson.t) list }

exception Failed of error

let error = function
  | Failed e -> Some e
  | Refused.Refused (code, why) -> Some { code; why; more = [] }
  | Invalid_argument why -> Some { code = 2; why; more = [] }
  | Databases.Invalid_name name -> Some { code = 73; why = Printf.sprintf "Invalid database name: '%s'" name; more = [] }
  | Store.Full_disk -> Some { code = 14031; why = "the disk is full"; more = [] }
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
let time = Clock.timestamp
