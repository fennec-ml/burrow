open Burrow
open Query

exception Closed

type mode = Off | Always | Times of int | Skip of int | Perhaps of float
type point = { mutable mode : mode; mutable data : Bson.t; mutable count : int (* how often it has come *) }
type t = { command : point; write : point; more : point; time : point; topology : Bson.t }

let make ~topology =
  let point () = { mode = Off; data = Document []; count = 0 } in
  { command = point (); write = point (); more = point (); time = point (); topology }

(* ---- setting them --------------------------------------------------------------------------------------- *)

let point t = function
  | "failCommand" -> t.command
  | "onPrimaryTransactionalWrite" -> t.write
  | "failGetMoreAfterCursorCheckout" -> t.more
  | "maxTimeAlwaysTimeOut" -> t.time
  | name -> Refused.refuse 266 "%s not found" name

let mode_of d =
  let number name most =
    let read v =
      match Bson.as_float v with
      | None -> Refused.refuse 14 "Expected field \"%s\" to have numeric type, but found %s" name (Schema.type_name v)
      | Some n when not (n >= 0. && n <= most) -> Refused.refuse 2 "'%s' option to 'mode' must be between 0 and %.0f; found %g" name most n
      | Some n -> n
    in
    Option.map read (Bson.get d name)
  in
  let largest = Int32.to_float Int32.max_int in
  match (number "times" largest, number "skip" largest, number "activationProbability" 1.) with
  | Some n, _, _ -> Times (int_of_float n)
  | _, Some n, _ -> Skip (int_of_float n)
  | _, _, Some chance -> Perhaps chance
  | None, None, None -> Refused.refuse 2 "'mode' must be one of 'off', 'alwaysOn', '{times:n}', '{skip:n}' or '{activationProbability:p}'"

let configure t cmd =
  let point = point t (Option.value ~default:"" (Fields.text cmd "configureFailPoint")) in
  let mode =
    match Bson.get cmd "mode" with
    | None -> Refused.refuse 20 "When setting a failpoint, you must supply a 'mode'"
    | Some (String "off") -> Off
    | Some (String "alwaysOn") -> Always
    | Some (String other) -> Refused.refuse 2 "unknown mode: %s" other
    | Some (Document _ as d) -> mode_of d
    | Some _ -> Refused.refuse 14 "'mode' must be a string or JSON object"
  in
  if Fields.there cmd "data" && Fields.object_opt cmd "data" = None then Refused.refuse 14 "the 'data' option must be a JSON object";
  point.mode <- mode;
  point.data <- Fields.object_ cmd "data";
  Answer.values [ ("count", Int point.count) ]

(* ---- whether it is time ------------------------------------------------------------------------------------ *)

(* for something that it is meant for *)
let comes p =
  let now =
    match p.mode with
    | Off | Times 0 -> false
    | Always | Skip 0 -> true
    | Times n -> p.mode <- Times (n - 1); true
    | Skip n -> p.mode <- Skip (n - 1); false
    | Perhaps chance -> Random.float 1. < chance
  in
  if now then p.count <- p.count + 1;
  now

let rec comes_in p n = n > 0 && (comes p || comes_in p (n - 1))

(* The first thing that a connection says is who it is, and that can fail too. *)
let application (peer : Peer.t) cmd =
  let program = if peer.program = None then Fields.object_opt cmd "client" else peer.program in
  Option.bind (Option.bind program (fun p -> Fields.object_opt p "application")) (fun a -> Fields.text a "name")

let namespace db cmd =
  match (Bson.fields cmd, Fields.text cmd "collection") with
  | (_, String name) :: _, _ | _, Some name -> db ^ "." ^ name
  | (name, _) :: _, None -> db ^ ".$cmd." ^ name
  | [], None -> db

let is_meant data peer ~names ~db cmd =
  let same option value = match Fields.text data option with None -> true | wanted -> wanted = value () in
  List.exists (function Bson.String name -> List.mem name names | _ -> false) (Fields.list data "failCommands")
  && same "appName" (fun () -> application peer cmd)
  && same "namespace" (fun () -> Some (namespace db cmd))

(* ---- failing ------------------------------------------------------------------------------------------------- *)

let labels data otherwise =
  match Bson.get data "errorLabels" with
  | Some (Array given) -> List.filter_map (function Bson.String label -> Some label | _ -> None) given
  | _ -> otherwise

let of_state = [ 189; 10107; 11602; 13435; 13436 ]
let state t code = if List.mem code of_state then [ ("topologyVersion", t.topology) ] else []
let refused t data cmd code why = Answer.refused (Answer.labelled (labels data (Labels.of_error cmd code)) { code; why; more = state t code })

(* it stands before "ok" *)
let with_concern t data cmd error (answer : Answer.t) =
  let code = Option.value ~default:0 (Fields.number error "code") in
  let ok, rest = List.partition (fun (name, _) -> name = "ok") answer in
  rest @ [ Answer.value "writeConcernError" error ] @ ok @ Answer.labels (labels data (Labels.of_write_concern cmd code)) @ Answer.values (state t code)

let fail t running cmd f =
  let data = t.command.data in
  let ms = if Fields.flag data "blockConnection" then Fields.number data "blockTimeMS" else None in
  Option.iter (fun ms -> Running.waiting running (fun () -> Eio_unix.sleep (float_of_int ms /. 1000.))) ms;
  if Fields.flag data "closeConnection" then raise Closed;
  match (Fields.number data "errorCode", Fields.object_opt data "writeConcernError") with
  | Some code, _ when code <> 0 -> refused t data cmd code "Failing command via 'failCommand' failpoint"
  | _, Some error -> with_concern t data cmd error (f ())
  | _ -> f ()

(* How many statements have written something just now. A numbered one is about one document. *)
let written (answer : Answer.t) =
  let value name = match List.assoc_opt name answer with Some (Codec.Value v) -> v | _ -> Bson.Null in
  let number v = Option.value ~default:0 (Fields.whole v) in
  let sum = List.fold_left (fun sum name -> sum + number (value name)) 0 [ "n"; "nInserted"; "nMatched"; "nUpserted"; "nDeleted" ] in
  let found = Option.fold ~none:0 ~some:number (Bson.get (value "lastErrorObject") "n") in
  let before = match (value "retriedStmtIds", value "retriedStmtId") with Array l, _ -> List.length l | _, Int _ -> 1 | _ -> 0 in
  sum + found - before

let statements cmd ~beside =
  List.fold_left (fun n name -> max n (List.length (Fields.list cmd name))) (max 1 beside) [ "documents"; "updates"; "deletes"; "ops" ]

let write t ~commits ~beside cmd f =
  let p = t.write in
  let data = p.data in
  let closes = Fields.flag ~default:true data "closeConnection" in
  match Fields.number data "failBeforeCommitExceptionCode" with
  | Some code when comes_in p (statements cmd ~beside) -> if closes then raise Closed else refused t data cmd code "Failing write due to failpoint. The write must not be reflected."
  | Some _ -> f ()
  | None ->
    let answer = f () in
    if comes_in p (if commits then 1 else written answer) && closes then raise Closed;
    answer

let more t ~limited =
  if limited && comes t.time then Refused.refuse 50 "operation exceeded time limit";
  if comes t.more then
    Refused.refuse (Option.value ~default:1 (Fields.number t.more.data "errorCode")) "Hit the 'failGetMoreAfterCursorCheckout' failpoint"

let command t peer running ~names ~db ~beside cmd f =
  let is name = List.mem name names in
  let commits = is "commitTransaction" in
  if is "configureFailPoint" then f ()
  else if Fields.there cmd "maxTimeMS" && comes t.time then Answer.refused { code = 50; why = "operation exceeded time limit"; more = [] }
  else if is_meant t.command.data peer ~names ~db cmd && comes t.command then fail t running cmd f
  else if t.write.mode <> Off && Fields.there cmd "txnNumber" && (commits || not (Fields.there cmd "autocommit")) then write t ~commits ~beside cmd f
  else f ()
