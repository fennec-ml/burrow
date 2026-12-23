open Query

let signature = Fields.(make ~others:true ~needed:[ "hash"; "keyId" ] [ ("hash", Bytes); ("keyId", Number) ])
let cluster_time = Fields.(make ~others:true ~needed:[ "clusterTime" ] [ ("clusterTime", Time); ("signature", Part signature) ])
let preference = Fields.(make ~others:true ~needed:[ "mode" ] [ ("mode", Text) ])
let read_concern = Fields.(make [ ("level", Text); ("afterClusterTime", Time); ("atClusterTime", Time); ("afterOpTime", Object); ("provenance", Text) ])

let fields =
  Fields.[ ("$db", Text); ("lsid", Part (make ~needed:[ "id" ] [ ("id", Bytes); ("uid", Bytes) ])); ("txnNumber", Long); ("autocommit", Flag);
           ("startTransaction", Flag); ("$clusterTime", Part cluster_time); ("$configTime", Any); ("$topologyTime", Any); ("$readPreference", Part preference);
           ("readConcern", Part read_concern); ("writeConcern", Object); ("maxTimeMS", Number); ("comment", Any); ("apiVersion", Text); ("apiStrict", Flag);
           ("apiDeprecationErrors", Flag); ("$client", Any); ("$audit", Any); ("mayBypassWriteBlocking", Flag); ("rawData", Flag); ("maxTimeMSOpOnly", Any);
           ("ok", Any) ]

(* a member takes over the latest time that it hears of, but not from anybody whose clock is wrong *)
let check_time v =
  let now = int_of_float (Unix.gettimeofday ()) and a_year = 365 * 86400 in
  match Bson.get v "clusterTime" with
  | Some (Timestamp { t; _ }) when t > now + a_year -> Refused.refuse 205 "New $clusterTime, %d, is too far from this node's wall clock time, %d." t now
  | _ -> ()

let modes = [ "primary"; "primaryPreferred"; "secondary"; "secondaryPreferred"; "nearest" ]

let check cmd =
  let one (name, v) =
    match (name, Fields.text v "mode") with
    | "$clusterTime", _ -> check_time v
    | "$readPreference", Some mode when not (List.mem mode modes) ->
      Refused.refuse 2 "Enumeration value '%s' for field 'readPreference.mode' is not a valid value." mode
    | _ -> ()
  in
  List.iter one (Bson.fields cmd)

let longest = 0x7fffffff

let time cmd =
  match Option.bind (Bson.get cmd "maxTimeMS") (Fields.exact "maxTimeMS") with
  | Some ms when ms < 0 -> Refused.refuse 2 "BSON field 'maxTimeMS' value must be >= 0, actual value '%d'" ms
  | Some ms when ms > longest -> Refused.refuse 2 "BSON field 'maxTimeMS' value must be <= %d, actual value '%d'" longest ms
  | ms -> Option.map (fun ms -> float_of_int ms /. 1000.) ms

let time_limit cmd = match time cmd with Some 0. -> None | limit -> limit
