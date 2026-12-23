open Burrow
open Query

type t = Bson.t

let document t = t
let term = 1
let version t = Option.value ~default:1 (Fields.number t "version")
let member t = match Fields.list t "members" with m :: _ -> m | [] -> Bson.doc []
let host t ~reached = Option.value ~default:reached (Fields.text (member t) "host")

(* ---- what it is if nobody says anything ------------------------------------------------------------------- *)

let usual_member =
  [ ("_id", Bson.Int 0); ("host", Null); ("arbiterOnly", Bool false); ("buildIndexes", Bool true); ("hidden", Bool false); ("priority", Int 1);
    ("tags", Bson.doc []); ("secondaryDelaySecs", Int64 0L); ("votes", Int 1) ]

let usual_settings =
  [ ("chainingAllowed", Bson.Bool true); ("heartbeatIntervalMillis", Int 2000); ("heartbeatTimeoutSecs", Int 10); ("electionTimeoutMillis", Int 10000);
    ("catchUpTimeoutMillis", Int (-1)); ("catchUpTakeoverDelayMillis", Int 30000); ("getLastErrorModes", Bson.doc []);
    ("getLastErrorDefaults", Bson.doc [ ("w", Int 1); ("wtimeout", Int 0) ]) ]

(* each field in its place, as it was given or as usual *)
let filled usual given =
  let one (name, v) = match Bson.get given name with None | Some Bson.Null -> if v = Bson.Null then None else Some (name, v) | Some v -> Some (name, v) in
  List.filter_map one usual

let with_port host = if String.contains host ':' && not (String.ends_with ~suffix:"]" host) then host else Printf.sprintf "%s:%d" host Url.default_port

let whole ~name ~id ~version given =
  let settings = filled usual_settings (Fields.object_ given "settings") @ [ ("replicaSetId", id) ] in
  let complete (name, v) = (name, match (name, v) with "host", Bson.String host -> Bson.String (with_port host) | _ -> v) in
  let member = Bson.Document (List.map complete (filled usual_member (member given))) in
  Bson.doc
    [ ("_id", String name); ("version", Int version); ("term", Int term); ("members", Array [ member ]); ("protocolVersion", Int64 1L);
      ("writeConcernMajorityJournalDefault", Bool (Fields.flag ~default:true given "writeConcernMajorityJournalDefault")); ("settings", Bson.Document settings) ]

let new_id () = Bson.Object_id (Id.object_id ())

let usual ?host name =
  let member = Bson.doc (match host with Some host -> [ ("host", String host) ] | None -> []) in
  whole ~name ~id:(new_id ()) ~version:1 (Bson.doc [ ("members", Array [ member ]) ])

let set_host t host =
  let member = List.concat_map (fun (name, v) -> if name = "_id" then [ (name, v); ("host", Bson.String host) ] else if name = "host" then [] else [ (name, v) ]) (Bson.fields (member t)) in
  Bson.Document (List.map (fun (name, v) -> (name, if name = "members" then Bson.Array [ Document member ] else v)) (Bson.fields t))

let shown t ~reached = set_host t (host t ~reached)
let kept ~name doc = if Fields.text doc "_id" = Some name then Some doc else None

(* ---- what someone wants it to be ---------------------------------------------------------------------------- *)

let member_fields =
  Fields.(make ~needed:[ "_id"; "host" ]
    [ ("_id", Number); ("host", Text); ("arbiterOnly", Flag); ("buildIndexes", Flag); ("hidden", Flag); ("priority", Number); ("tags", Object);
      ("secondaryDelaySecs", Number); ("votes", Number); ("horizons", Object) ])

let setting_fields =
  Fields.(make ~others:true
    [ ("chainingAllowed", Flag); ("heartbeatIntervalMillis", Number); ("heartbeatTimeoutSecs", Number); ("electionTimeoutMillis", Number);
      ("catchUpTimeoutMillis", Number); ("catchUpTakeoverDelayMillis", Number); ("getLastErrorModes", Object); ("getLastErrorDefaults", Object) ])

let fields ~needed =
  Fields.(make ~needed
    [ ("_id", Text); ("version", Number); ("term", Any); ("members", List); ("protocolVersion", Number); ("writeConcernMajorityJournalDefault", Flag);
      ("configsvr", Flag); ("settings", Part setting_fields) ])

let refuse code = Refused.refuse code

(* what is wrong with a document has one number here, whatever it is *)
let as_wrong ?(where = "") f = try f () with Refused.Refused (_, why) -> refuse 93 "%s%s" where why

let is_never_elected m = match Bson.get m "priority" with Some (Float p) -> p <= 0. | Some p -> Fields.whole p <= Some 0 | None -> false

let check_member code m =
  as_wrong ~where:(Printf.sprintf "member: %s :: caused by :: " (Shown.value m)) (fun () ->
      Fields.check_all member_fields "MemberConfig" m;
      let host = Option.value ~default:"" (Fields.text m "host") and id = Option.value ~default:0 (Fields.number m "_id") in
      if host = "" then refuse 93 "Empty host component parsing HostAndPort from \"\"";
      if host.[0] <> '[' && List.length (String.split_on_char ':' host) > 2 then
        refuse 93 "More than one ':' detected. If this is an ipv6 address, it needs to be surrounded by '[' and ']'; %s" host;
      if id < 0 then refuse 93 "_id field value of %d can't be a negative number" id;
      if Fields.number m "votes" > Some 1 then refuse 93 "BSON field 'votes' value must be <= 1, actual value '%d'" (Option.get (Fields.number m "votes"));
      let without_priority what = if not (is_never_elected m) then refuse 93 "priority must be 0 when %s" what in
      if Fields.flag m "hidden" then without_priority "hidden=true";
      if not (Fields.flag ~default:true m "buildIndexes") then without_priority "buildIndexes=false";
      if Fields.number m "secondaryDelaySecs" > Some 0 then without_priority "secondaryDelaySecs is used");
  if Fields.flag m "arbiterOnly" || is_never_elected m then
    refuse code "Replica set configuration must contain at least one non-arbiter member with priority > 0";
  if Fields.number m "votes" = Some 0 then refuse code "Replica set configuration contains 0 voting members, but must be at least 1 and no more than 7"

let check_name ~name ~first given =
  if given <> name then
    if first then
      refuse 93 "Rejecting initiate with a set name that differs from command line set name, initiate set name: %s, command line set name: %s" given name
    else refuse 93 "Rejecting reconfig where new config set name differs from command line set name, new config set name: %s, old config set name: %s" given name

let id t = Option.bind (Fields.object_opt t "settings") (fun s -> Bson.get s "replicaSetId")
let shown_id = function Some (Bson.Object_id id) -> id | _ -> ""

let read ~name ?was ?(force = false) doc =
  let first = was = None in
  let code = if first then 93 else 103 in
  as_wrong (fun () -> Fields.check_all (fields ~needed:(if first then [ "_id"; "members" ] else [ "_id"; "version"; "members" ])) "ReplSetConfig" doc);
  let wanted = Option.value ~default:1 (Fields.number doc "version") in
  if wanted < 1 then refuse 93 "BSON field 'version' value must be > 0, actual value '%d'" wanted;
  if Fields.flag doc "configsvr" then refuse code "Nodes being used for config servers must be started with the --configsvr flag";
  check_name ~name ~first (Option.get (Fields.text doc "_id"));
  (match Fields.list doc "members" with
   | [ member ] -> check_member code member
   | [] -> refuse 93 "Replica set configuration contains 0 members, but must have at least 1 and no more than  50"
   | _ -> refuse code "Burrow is the only member of its replica set, and cannot get others");
  match was with
  | None -> whole ~name ~id:(Option.value ~default:(new_id ()) (id doc)) ~version:wanted doc
  | Some was ->
    let old = version was in
    if id doc <> None && id doc <> id was then
      refuse 103 "New and old configurations differ in replica set ID; old was %s, and new is %s" (shown_id (id was)) (shown_id (id doc));
    if wanted <= old && not force then
      refuse 103
        "New replica set configuration version and term must be greater than old, but {version: %d, term: %d} is not greater than {version: %d, term: %d} for \
         replica set %s"
        wanted term old term name;
    whole ~name ~id:(Option.get (id was)) ~version:(if force then max wanted (old + 10_000) else wanted) doc
