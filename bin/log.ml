type severity = Info | Warning | Error | Fatal | Debug

type t = {
  settings : Settings.log;
  on_terminal : bool;
  mutable out : Unix.file_descr;
  mutable written : int;
  recent : string Queue.t;
  mutable warnings : string list;
}

let kept = 1024
let letter = function Info -> "I" | Warning -> "W" | Error -> "E" | Fatal -> "F" | Debug -> "D1"

(* ---- the file ------------------------------------------------------------------------------------------ *)

let open_ file ~append = Unix.openfile file ([ Unix.O_WRONLY; O_CREAT; O_CLOEXEC ] @ if append then [ O_APPEND ] else [ O_TRUNC ]) 0o600

(* [x.log.2026-12-23T01-50-00], and [x.log.2026-12-23T01-50-00-2] if that is a second one within a second *)
let put_aside file =
  let t = Unix.gmtime (Unix.time ()) in
  let name = Printf.sprintf "%s.%04d-%02d-%02dT%02d-%02d-%02d" file (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec in
  let rec free n = let other = Printf.sprintf "%s-%d" name n in if Sys.file_exists other then free (n + 1) else other in
  Unix.rename file (if Sys.file_exists name then free 2 else name)

let make (settings : Settings.log) =
  let out =
    match settings.file with
    | None -> Unix.stdout
    | Some file ->
      if (not settings.append) && Sys.file_exists file then put_aside file;
      open_ file ~append:settings.append
  in
  { settings; on_terminal = settings.file = None && Unix.isatty out; out; written = 0; recent = Queue.create (); warnings = [] }

let rotate t =
  match t.settings.file with
  | None -> ()
  | Some file ->
    if not t.settings.reopen then put_aside file;
    let old = t.out in
    t.out <- open_ file ~append:t.settings.reopen;
    Unix.close old

(* ---- lines ----------------------------------------------------------------------------------------------- *)

(* where the clock of this place stands beside that of the world, in minutes *)
let offset at =
  let local = Unix.localtime at and utc = Unix.gmtime at in
  let days = compare (local.tm_year, local.tm_yday) (utc.tm_year, utc.tm_yday) in
  (((days * 24) + local.tm_hour - utc.tm_hour) * 60) + local.tm_min - utc.tm_min

let time ~utc at =
  let millis = int_of_float (Float.rem at 1. *. 1000.) in
  let t = if utc then Unix.gmtime at else Unix.localtime at in
  let zone =
    if utc then "Z" else let minutes = offset at in Printf.sprintf "%c%02d:%02d" (if minutes < 0 then '-' else '+') (abs minutes / 60) (abs minutes mod 60)
  in
  Printf.sprintf "%04d-%02d-%02dT%02d:%02d:%02d.%03d%s" (t.tm_year + 1900) (t.tm_mon + 1) t.tm_mday t.tm_hour t.tm_min t.tm_sec millis zone

let line ~utc ~at severity component id ~context message fields ~startup =
  let text s = Json.to_string (Json.String s) in
  let padded width s = Printf.sprintf "%-*s" width (s ^ ",") in
  Printf.sprintf "{\"t\":{\"$date\":%s},\"s\":%s\"c\":%s\"id\":%s\"ctx\":%s,\"msg\":%s%s%s}\n" (text (time ~utc at)) (padded 6 (text (letter severity)))
    (padded 12 (text component)) (padded 9 (string_of_int id)) (text context) (text message)
    (match fields with [] -> "" | fields -> ",\"attr\":" ^ Ejson.to_relaxed_string (Bson.Document fields))
    (if startup then ",\"tags\":[\"startupWarnings\"]" else "")

(* Nobody may be there to read it, and that ends nothing. *)
let write_out t line =
  let bytes = Bytes.unsafe_of_string line in
  let rec go from =
    if from < Bytes.length bytes then
      match Unix.write t.out bytes from (Bytes.length bytes - from) with
      | n -> go (from + n)
      | exception Unix.Unix_error (EINTR, _, _) -> go from
      | exception Unix.Unix_error ((EAGAIN | EWOULDBLOCK), _, _) -> ignore (Unix.select [] [ t.out ] [] 1.); go from
      | exception Unix.Unix_error _ -> ()
  in
  go 0

(* ---- for a person ------------------------------------------------------------------------------------------ *)

(* Who has started it on a terminal wants to hear what goes wrong, who logs in, and what is slow. All that a program waits for, and the connections that
   come and go, would hide it; what is to know at the start and at the end is told in other words. Those with small numbers are Burrow's own. *)
let is_for_people severity component id ~startup = (not startup) && component <> "CONTROL" && (severity <> Info || List.mem component [ "ACCESS"; "COMMAND" ]) || id < 10

let plain ~at message fields =
  let t = Unix.localtime at in
  let fields = match fields with [] -> "" | fields -> " " ^ Ejson.to_relaxed_string (Bson.Document fields) in
  Printf.sprintf "%02d:%02d:%02d %s%s\n" t.tm_hour t.tm_min t.tm_sec message fields

let tell t text = if t.on_terminal then write_out t (text ^ "\n"); t.on_terminal

(* ---- both ------------------------------------------------------------------------------------------------------ *)

let say t ?(severity = Info) ?(startup = false) component id ~context message fields =
  let at = Unix.gettimeofday () in
  let line = line ~utc:t.settings.utc ~at severity component id ~context message fields ~startup in
  t.written <- t.written + 1;
  Queue.push line t.recent;
  if Queue.length t.recent > kept then ignore (Queue.pop t.recent);
  if startup then t.warnings <- line :: t.warnings;
  if not t.on_terminal then write_out t line else if is_for_people severity component id ~startup then write_out t (plain ~at message fields)

let recent t = function
  | "global" -> Some (t.written, List.of_seq (Queue.to_seq t.recent))
  | "startupWarnings" -> Some (List.length t.warnings, List.rev t.warnings)
  | _ -> None
