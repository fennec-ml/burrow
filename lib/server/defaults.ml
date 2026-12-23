open Query

type t = { write : Write_concern.t option; said : (string * Bson.t) list  (* by somebody, as it is written down *) }

let none = { write = None; said = [] }
let majority = Bson.doc [ ("w", String "majority"); ("wtimeout", Int 0) ]
let usual = { write = Some (Write_concern.read ~alone:false majority); said = [] }
let write t = t.write

(* ---- as it is written down ----------------------------------------------------------------------------- *)

let write_field = "defaultWriteConcern"
let read_field = "defaultReadConcern"
let id = Bson.doc [ ("_id", String "ReadWriteConcernDefaults") ]
let written said = Bson.Document (Bson.fields id @ said)
let document t = if t.said = [] then None else Some (written t.said)

let of_document doc =
  let write = Option.value ~default:majority (Fields.object_opt doc write_field) in
  { write = Some (Write_concern.read ~alone:false write); said = List.filter (fun (name, _) -> name <> "_id") (Bson.fields doc) }

let shown t =
  let source name = (name ^ "Source", Bson.String (if List.mem_assoc name t.said then "global" else "implicit")) in
  let of_ name usual = (name, Option.value ~default:usual (List.assoc_opt name t.said)) in
  [ of_ read_field (Bson.doc [ ("level", String "local") ]); of_ write_field majority ]
  @ List.filter (fun (name, _) -> String.starts_with ~prefix:"update" name) t.said
  @ [ source write_field; source read_field ]

(* ---- changing it ------------------------------------------------------------------------------------------ *)

let checked_write d =
  if not (Fields.there d "w") then Refused.refuse 2 "Default write concern must have 'w' field.";
  let c = Write_concern.read ~alone:false d in
  if Option.bind c.w Fields.whole = Some 0 then Refused.refuse 2 "Unacknowledged write concern is not suitable for the default write concern";
  Option.iter (fun (code, why) -> Refused.refuse code "%s" why) (Write_concern.unsatisfied c);
  let given = List.filter (fun (name, _) -> name <> "wtimeout") (Bson.fields d) in
  Bson.Document (given @ [ ("wtimeout", Int c.wtimeout) ])

let checked_read d =
  match Fields.text d "level" with
  | Some ("local" | "available" | "majority") -> d
  | Some (("snapshot" | "linearizable") as level) -> Refused.refuse 2 "level: '%s' is not suitable for the default read concern" level
  | Some level -> Refused.refuse 2 "Enumeration value '%s' for field 'readConcern.level' is not a valid value." level
  | None -> Refused.refuse 2 "Default read concern must have 'level' field."

let change t ~write ~read ~at =
  let kept name = Option.map (fun v -> (name, v)) (List.assoc_opt name t.said) in
  let write =
    match write with
    | None -> kept write_field
    | Some (Bson.Document []) when kept write_field <> None -> Refused.refuse 20 "The global default write concern cannot be unset once it is set."
    | Some (Document []) -> None
    | Some d -> Some (write_field, checked_write d)
  and read = match read with None -> kept read_field | Some (Bson.Document []) -> None | Some d -> Some (read_field, checked_read d) in
  let said = List.filter_map Fun.id [ read; write; Some ("updateOpTime", at); Some ("updateWallClockTime", Answer.now ()) ] in
  of_document (written said)
