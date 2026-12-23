open Query

let time = Fields.(make [ ("clusterTime", Any); ("signature", Any) ])
let preference = Fields.(make ~others:true ~needed:[ "mode" ] [ ("mode", Text) ])
let read_concern = Fields.(make [ ("level", Text); ("afterClusterTime", Any); ("atClusterTime", Any); ("afterOpTime", Any); ("provenance", Text) ])

let fields =
  Fields.[ ("$db", Text); ("lsid", Part (make ~needed:[ "id" ] [ ("id", Bytes); ("uid", Bytes) ])); ("txnNumber", Long); ("autocommit", Flag); ("startTransaction", Flag);
           ("$clusterTime", Part time); ("$configTime", Any); ("$topologyTime", Any); ("$readPreference", Part preference); ("readConcern", Part read_concern);
           ("writeConcern", Object); ("maxTimeMS", Any); ("comment", Any); ("apiVersion", Text); ("apiStrict", Flag); ("apiDeprecationErrors", Flag); ("$client", Any);
           ("$audit", Any); ("mayBypassWriteBlocking", Flag); ("rawData", Flag); ("maxTimeMSOpOnly", Any); ("ok", Any) ]

let modes = [ "primary"; "primaryPreferred"; "secondary"; "secondaryPreferred"; "nearest" ]

let check cmd =
  (match Fields.text cmd "apiVersion" with
   | Some "1" -> ()
   | Some v -> Refused.refuse 322 "API version must be \"1\", not \"%s\"" v
   | None ->
     if Fields.there cmd "apiStrict" || Fields.there cmd "apiDeprecationErrors" then
       Refused.refuse 4886600 "Provided apiStrict and/or apiDeprecationErrors without passing apiVersion");
  match Fields.text (Fields.object_ cmd "$readPreference") "mode" with
  | Some mode when not (List.mem mode modes) -> Refused.refuse 2 "Enumeration value '%s' for field '$readPreference.mode' is not a valid value." mode
  | _ -> ()

let longest = 0x7fffffff

let time_limit cmd =
  match Bson.get cmd "maxTimeMS" with
  | None | Some Null -> None
  | Some v -> (
    match Bson.as_float v with
    | None -> Fields.wrong "maxTimeMS" v "s '[int, double, long, decimal]'"
    | Some ms when not (Float.is_integer ms) -> Refused.refuse 9 "Expected an integer: maxTimeMS: %s" (Shown.value v)
    | Some ms when ms < 0. || ms > float_of_int longest -> Refused.refuse 2 "%s value for maxTimeMS is out of range [0, %d]" (Shown.value v) longest
    | Some 0. -> None
    | Some ms -> Some (ms /. 1000.))
