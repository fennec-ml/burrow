(* Commands of every kind, as they should be, and values that belong into none. *)

open Support

let id = Bson.Binary { subtype = 4; data = String.make 16 '\001' }
let lsid = ("lsid", d [ ("id", id) ])
let pipeline stages = [ ("aggregate", s "c"); ("pipeline", l stages); ("cursor", d []) ]

let reading =
  [ [ ("find", s "c"); ("filter", d [ ("a", d [ ("$gt", i 1) ]); ("$or", l [ d [ ("b", i 1) ]; d [ ("t", s "x") ] ]) ]); ("sort", d [ ("a", i 1) ]);
      ("projection", d [ ("a", i 1); ("l", d [ ("$slice", i 1) ]) ]); ("skip", i 1); ("limit", i 2); ("batchSize", i 1); ("hint", d [ ("a", i 1) ]);
      ("let", d [ ("x", i 1) ]); ("maxTimeMS", i 1000); ("collation", d [ ("locale", s "simple") ]); ("singleBatch", yes); ("comment", s "why");
      ("readConcern", d [ ("level", s "local") ]); lsid ];
    [ ("count", s "c"); ("query", d [ ("a", d [ ("$in", l [ i 1; i 2 ]) ]) ]); ("limit", i 5); ("skip", i 1); ("hint", s "_id_") ];
    [ ("distinct", s "c"); ("key", s "a"); ("query", d [ ("b", d [ ("$exists", yes) ]) ]) ];
    [ ("getMore", Int64 1L); ("collection", s "c"); ("batchSize", i 1); ("maxTimeMS", i 5) ];
    [ ("killCursors", s "c"); ("cursors", l [ Int64 1L ]) ];
    pipeline
      [ d [ ("$match", d [ ("a", d [ ("$gte", i 0) ]) ]) ]; d [ ("$group", d [ ("_id", s "$b"); ("n", d [ ("$sum", i 1) ]); ("all", d [ ("$push", s "$a") ]) ]) ];
        d [ ("$sort", d [ ("n", i (-1)) ]) ]; d [ ("$limit", i 3) ]; d [ ("$skip", i 1) ]; d [ ("$project", d [ ("n", d [ ("$add", l [ s "$n"; i 1 ]) ]) ]) ] ];
    pipeline
      [ d [ ("$lookup", d [ ("from", s "c"); ("localField", s "a"); ("foreignField", s "b"); ("as", s "found") ]) ]; d [ ("$unwind", s "$found") ];
        d [ ("$addFields", d [ ("x", d [ ("$cond", l [ d [ ("$gt", l [ s "$a"; i 1 ]) ]; s "$$ROOT"; d [ ("$literal", i 1) ] ]) ]) ]) ];
        d [ ("$facet", d [ ("one", l [ d [ ("$count", s "n") ] ]) ]) ] ];
    pipeline [ d [ ("$bucket", d [ ("groupBy", s "$a"); ("boundaries", l [ i 0; i 5; i 10 ]); ("default", s "other") ]) ] ];
    pipeline [ d [ ("$changeStream", d [ ("fullDocument", s "updateLookup") ]) ]; d [ ("$match", d [ ("operationType", s "insert") ]) ] ];
    pipeline [ d [ ("$collStats", d [ ("storageStats", d []); ("count", d []) ]) ] ];
    pipeline [ d [ ("$out", s "made") ] ];
    pipeline [ d [ ("$merge", d [ ("into", s "made"); ("on", s "_id"); ("whenMatched", s "merge"); ("whenNotMatched", s "insert") ]) ] ];
    [ ("explain", d [ ("find", s "c"); ("filter", d [ ("a", i 1) ]) ]); ("verbosity", s "executionStats") ] ]

let writing =
  [ [ ("insert", s "w"); ("documents", l [ d [ ("a", i 1) ]; d [ ("_id", s "x") ] ]); ("ordered", yes); ("writeConcern", d [ ("w", i 1); ("j", yes) ]) ];
    [ ("update", s "w");
      ("updates",
       l [ d [ ("q", d [ ("a", i 1) ]); ("u", d [ ("$inc", d [ ("a", i 1) ]); ("$set", d [ ("l.$[e]", i 1) ]) ]); ("arrayFilters", l [ d [ ("e", i 1) ] ]); ("multi", yes) ];
           d [ ("q", d [ ("a", i 9) ]); ("u", l [ d [ ("$set", d [ ("n", s "$$x") ]) ] ]); ("c", d [ ("x", i 1) ]); ("upsert", yes); ("sort", d [ ("a", i 1) ]) ] ]) ];
    [ ("delete", s "w"); ("deletes", l [ d [ ("q", d [ ("a", i 1) ]); ("limit", i 1); ("hint", d [ ("_id", i 1) ]) ] ]); ("ordered", yes) ];
    [ ("findAndModify", s "w"); ("query", d [ ("a", i 1) ]); ("sort", d [ ("a", i 1) ]); ("update", d [ ("$push", d [ ("l", d [ ("$each", l [ i 1 ]); ("$slice", i 3) ]) ]) ]);
      ("new", yes); ("upsert", yes); ("fields", d [ ("a", i 1) ]) ] ]

let on_admin =
  [ [ ("bulkWrite", i 1); ("ops", l [ d [ ("insert", i 0); ("document", d [ ("a", i 1) ]) ]; d [ ("update", i 0); ("filter", d []); ("updateMods", d [ ("$set", d [ ("a", i 1) ]) ]) ] ]);
      ("nsInfo", l [ d [ ("ns", s "t.w") ] ]); ("cursor", d [ ("batchSize", i 1) ]) ];
    [ ("listDatabases", i 1); ("filter", d [ ("name", s "t") ]); ("nameOnly", yes) ]; [ ("renameCollection", s "t.from"); ("to", s "t.to"); ("dropTarget", yes) ];
    [ ("getParameter", i 1); ("maxTransactionLockRequestTimeoutMillis", i 1) ]; [ ("currentOp", i 1); ("$all", yes) ]; [ ("killOp", i 1); ("op", i 999_999) ];
    [ ("commitTransaction", i 1); lsid; ("txnNumber", Int64 1L); ("autocommit", no) ]; [ ("getLog", s "global") ] ]

let others =
  [ [ ("create", s "made"); ("validator", d [ ("$jsonSchema", d [ ("bsonType", s "object"); ("required", l [ s "a" ]); ("properties", d [ ("a", d [ ("minimum", i 1) ]) ]) ]) ]);
      ("validationLevel", s "strict") ];
    [ ("collMod", s "w"); ("validator", d [ ("a", d [ ("$type", s "int") ]) ]); ("validationAction", s "warn"); ("index", d [ ("name", s "x"); ("expireAfterSeconds", i 5) ]) ];
    [ ("createIndexes", s "w");
      ("indexes",
       l [ d [ ("key", d [ ("a", i 1); ("b.c", i (-1)) ]); ("name", s "ab"); ("unique", no); ("sparse", yes) ];
           d [ ("key", d [ ("at", i 1) ]); ("name", s "at"); ("expireAfterSeconds", i 100); ("partialFilterExpression", d [ ("a", d [ ("$gt", i 1) ]) ]) ] ]) ];
    [ ("listCollections", i 1); ("filter", d [ ("name", s "c") ]); ("nameOnly", yes); ("cursor", d [ ("batchSize", i 1) ]) ];
    [ ("listIndexes", s "c"); ("cursor", d [ ("batchSize", i 1) ]) ]; [ ("dropIndexes", s "w"); ("index", s "none") ]; [ ("collStats", s "c"); ("scale", i 1) ];
    [ ("dbStats", i 1); ("scale", i 1024) ]; [ ("dataSize", s "t.c"); ("estimate", yes) ]; [ ("validate", s "c"); ("full", yes) ]; [ ("drop", s "made") ];
    [ ("hello", i 1); ("client", d [ ("driver", d [ ("name", s "x") ]) ]); ("saslSupportedMechs", s "admin.x"); ("speculativeAuthenticate", d [ ("saslStart", i 1); ("mechanism", s "SCRAM-SHA-256") ]) ];
    [ ("saslStart", i 1); ("mechanism", s "SCRAM-SHA-256"); ("payload", Binary { subtype = 0; data = "n,,n=x,r=y" }) ];
    [ ("usersInfo", d [ ("user", s "x"); ("db", s "t") ]); ("showPrivileges", yes) ]; [ ("createUser", s "one"); ("pwd", s "secret"); ("roles", l [ d [ ("role", s "read"); ("db", s "t") ] ]) ];
    [ ("createRole", s "some"); ("privileges", l [ d [ ("resource", d [ ("db", s "t"); ("collection", s "c") ]); ("actions", l [ s "find" ]) ] ]); ("roles", l []) ];
    [ ("connectionStatus", i 1); ("showPrivileges", yes) ]; [ ("endSessions", l [ d [ ("id", id) ] ]) ]; [ ("serverStatus", i 1) ]; [ ("profile", i (-1)) ] ]

(* ---- what does not belong there --------------------------------------------------------------------------------- *)

let rec deep n v = if n = 0 then v else deep (n - 1) (d [ ("$and", l [ v ]) ])

let strange : Bson.t list =
  [ Null; i (-1); i 0; Int64 Int64.max_int; Int64 Int64.min_int; Float Float.nan; Float infinity; Float 1.5; Decimal128 "NaN"; Decimal128 "1E+6000"; s ""; s "$"; s "$$"; s "$a..b"; s "a.\000";
    s "$$CURRENT"; no; d []; d [ ("$", i 1) ]; d [ ("$nope", i 1) ]; d [ ("a.b", d [ ("$gt", Null) ]) ]; l []; l [ Null ]; l [ l [ l [] ] ]; Object_id (String.make 24 'f'); Timestamp { t = 0; i = 0 };
    Date Int64.min_int; Regex { pattern = "("; options = "" }; Regex { pattern = "a*"; options = "xq" }; Binary { subtype = 4; data = "" }; Min_key; Max_key; Code "x"; Symbol "x"; deep 60 (d [ ("a", i 1) ]) ]
