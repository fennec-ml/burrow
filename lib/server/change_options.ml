open Burrow
open Query

type scope = Everything | Database of string | Collection of string * string
type beginning = Now | At of Clock.time | Behind of Resume_token.t
type t = { scope : scope; events : Change_event.options; beginning : beginning }

let flags =
  [ "showExpandedEvents"; "showRawUpdateDescription"; "matchCollectionUUIDForUpdateLookup"; "allChangesForCluster"; "allowToRunOnConfigDB"; "allowToRunOnSystemNS";
    "showMigrationEvents"; "showSystemEvents"; "showCommitTimestamp"; "ignoreRemovedShards" ]

let fields =
  Fields.(make
    ([ ("fullDocument", Text); ("fullDocumentBeforeChange", Text); ("resumeAfter", Object); ("startAfter", Object); ("startAtOperationTime", Any);
       ("supportedEvents", List); ("version", Text) ]
    @ List.map (fun name -> (name, Any)) flags))

let flag spec name =
  match Bson.get spec name with
  | None -> false
  | Some (Bool b) -> b
  | Some v -> Refused.refuse 14 "Field '%s' should be a boolean value, but found: %s" name (Schema.type_name v)

let choice spec name ~usual known =
  match Fields.text spec name with
  | None -> usual
  | Some value -> (
    match List.assoc_opt value known with
    | Some choice -> choice
    | None -> Refused.refuse 2 "Enumeration value '%s' for field '$changeStream.%s' is not a valid value." value name)

let events spec : Change_event.options =
  let kept = [ ("whenAvailable", Change_event.If_there); ("required", Required) ] in
  { full = choice spec "fullDocument" ~usual:Change_event.As_logged (("default", Change_event.As_logged) :: ("updateLookup", Looked_up) :: kept);
    before = choice spec "fullDocumentBeforeChange" ~usual:Change_event.As_logged (("off", Change_event.As_logged) :: kept);
    expanded = flag spec "showExpandedEvents"; raw = flag spec "showRawUpdateDescription"; same_collection = flag spec "matchCollectionUUIDForUpdateLookup" }

(* ---- where ------------------------------------------------------------------------------------------------- *)

let internal = [ "admin"; "config"; "local" ]

let scope ~db ~collection spec =
  if flag spec "allChangesForCluster" then begin
    if db <> "admin" || collection <> None then
      Refused.refuse 72 "A $changeStream with 'allChangesForCluster:true' may only be opened on the 'admin' database, and with no collection name; found %s.%s" db
        (Option.value ~default:"$cmd.aggregate" collection);
    Everything
  end
  else if List.mem db internal then Refused.refuse 73 "$changeStream may not be opened on the internal %s database" db
  else
    match collection with
    | Some name when Change_event.is_of_the_system name -> Refused.refuse 73 "$changeStream may not be opened on the internal %s.%s collection" db name
    | Some name -> Collection (db, name)
    | None -> Database db

(* ---- when ---------------------------------------------------------------------------------------------------- *)

let beginning spec =
  let token name = Fields.object_opt spec name in
  match (token "resumeAfter", token "startAfter", Bson.get spec "startAtOperationTime") with
  | Some _, Some _, _ -> Refused.refuse 50865 "Do not specify both 'resumeAfter' and 'startAfter' in a $changeStream stage"
  | (Some _, _, Some (Timestamp _)) | (_, Some _, Some (Timestamp _)) -> Refused.refuse 40674 "Only one type of resume option is allowed, but multiple were found"
  | Some token, None, _ -> (
    match Resume_token.of_bson token with
    | { event = Some { ends = true; _ }; _ } ->
      Refused.refuse 260 "Attempting to resume a change stream using 'resumeAfter' is not allowed from an invalidate notification"
    | token -> Behind token)
  | None, Some token, _ -> Behind (Resume_token.of_bson token)
  | None, None, (None | Some Null) -> Now
  | None, None, Some (Timestamp { t; i }) -> At (Clock.make t i)
  | None, None, Some v -> Fields.wrong "$changeStream.startAtOperationTime" v " 'timestamp'"

let read ~db ~collection spec =
  (match spec with
   | Bson.Document _ -> ()
   | v -> Refused.refuse 6188500 "$changeStream must take a nested object but found: $changeStream: %s" (Message.value v));
  Fields.check_all fields "$changeStream" spec;
  ignore (choice spec "version" ~usual:() [ ("v1", ()); ("v2", ()) ]);
  let events = events spec in
  List.iter (fun name -> ignore (flag spec name)) flags;
  { scope = scope ~db ~collection spec; events; beginning = beginning spec }
