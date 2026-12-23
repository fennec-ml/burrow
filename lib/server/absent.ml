open Query

let shards _ = Answer.values [ ("enabled", Bool false) ]
let no_shards _ = Refused.refuse 203 "Sharding is not enabled"
let locks _ = Answer.values [ ("lockInfo", Array []) ]
let filters ask = ignore (Ask.collection ask); Answer.values [ ("filters", Array []) ]

let connections _ =
  let zero names = List.map (fun name -> (name, Bson.Int 0)) names in
  Answer.values
    (zero
       [ "numClientConnections"; "numAScopedConnections"; "totalInUse"; "totalAvailable"; "totalLeased"; "totalCreated"; "totalRefreshing"; "totalRefreshed";
         "totalWasNeverUsed"; "totalWasUsedOnce"; "totalConnUsageTimeMillis"; "totalRejectedRequests"; "totalPendingRequests" ]
    @ [ ("pools", Document []); ("hosts", Document []); ("numReplicaSetMonitorsCreated", Int 0); ("replicaSets", Document []) ])

(* of JavaScript there was more to say once *)
let features (ask : Ask.t) =
  Answer.values [ ("js", Bson.doc [ ("utf8", Bool true) ]); ("oidMachine", Int64 (Int64.of_int (Hashtbl.hash (Status.host ask) land 0xffffff))) ]
