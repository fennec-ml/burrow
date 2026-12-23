(* The client that all of this is for. *)

open Support

let script =
  {|
db = db.getSiblingDB("lab");
const say = (what, v) => print(what + "=" + EJSON.stringify(v));
db.n.insertMany([{v:1},{v:2},{v:3},{v:4}]);
say("sum", db.n.aggregate([{$group:{_id:null,s:{$sum:"$v"}}}]).toArray()[0].s);
say("count", db.n.countDocuments({v:{$gte:3}}));
say("estimate", db.n.estimatedDocumentCount());
say("first", db.n.find().sort({v:-1}).limit(1).toArray()[0].v);
say("index", db.n.createIndex({v:1},{unique:true}));
say("indexes", db.n.getIndexes().map((x) => x.name));
say("plan", db.n.find({v:{$gt:2}}).explain().queryPlanner.winningPlan.inputStage.indexName);
try { db.n.insertOne({v:1}); } catch (e) { say("duplicate", e.code); }
say("modified", db.n.updateMany({}, {$set:{z:1}}).modifiedCount);
say("value", db.n.findOneAndUpdate({v:4}, {$inc:{v:10}}, {returnDocument:"after"}).v);
say("upserted", db.n.replaceOne({_id:"x"}, {v:9}, {upsert:true}).upsertedCount);
say("deleted", db.n.deleteOne({_id:"x"}).deletedCount);
say("decimal", db.n.insertOne({_id:"d", v:NumberDecimal("0.1")}).acknowledged && db.n.findOne({_id:"d"}).v.toString());
say("bulk", db.n.bulkWrite([{insertOne:{document:{_id:"b",v:50}}},{deleteOne:{filter:{_id:"b"}}}]).deletedCount);
db.big.insertMany(Array.from({length:1000}, (_, i) => ({_id:i})));
say("all", db.big.find().toArray().length);
say("stats", db.big.stats().count);
say("dbstats", db.stats().collections);
say("names", db.getCollectionNames());
say("renamed", db.big.renameCollection("bigger").ok);
const cs = db.n.watch();
cs.disableBlockWarnings();
db.n.insertOne({v:99});
say("change", cs.next().operationType);
cs.close();
say("dropped", db.bigger.drop());
say("dbs", db.adminCommand({listDatabases:1}).databases.map((x) => x.name));
say("gone", db.dropDatabase().dropped);
say("version", db.version());
|}

let expected =
  [ "sum=10"; "count=2"; "estimate=4"; "first=4"; "index=\"v_1\""; "indexes=[\"_id_\",\"v_1\"]"; "plan=\"v_1\""; "duplicate=11000"; "modified=4";
    "value=14"; "upserted=1"; "deleted=1"; "decimal=\"0.1\""; "bulk=1"; "all=1000"; "stats=1000"; "dbstats=2"; "names=[\"big\",\"n\"]"; "renamed=1";
    "change=\"insert\""; "dropped=true"; "dbs=[\"lab\"]"; "gone=\"lab\""; "version=\"8.0.0\"" ]

let on_path name = List.exists (fun dir -> Sys.file_exists (Filename.concat dir name)) (String.split_on_char ':' (Sys.getenv "PATH"))

let%test_unit "mongosh logs in and works" =
  if not (on_path "mongosh") then skip "needs mongosh";
  Eio_main.run @@ fun env ->
  Eio.Switch.run @@ fun sw ->
  let net = Eio.Stdenv.net env and dir = directory () in
  let port =
    Eio.Switch.run @@ fun sw ->
    match Eio.Net.listening_addr (Eio.Net.listen ~sw ~backlog:1 net (`Tcp (Eio.Net.Ipaddr.V4.loopback, 0))) with
    | `Tcp (_, port) -> port
    | `Unix _ -> assert false
    | exception Unix.Unix_error (EPERM, _, _) when Sys.getenv_opt "OPAM_PACKAGE_NAME" <> None -> skip "needs a port, and opam gives it none on macOS"
  in
  let databases = Burrow.Databases.at ~sw ~durability:No_sync (Filename.concat dir "data") in
  Burrow_server.serve ~sw ~net ~addr:(`Tcp (Eio.Net.Ipaddr.V4.loopback, port)) ~users:[ Burrow_server.user "ada" ~password:"love/lace" ] databases;
  let file = Filename.concat dir "script.js" and out = Buffer.create 1000 in
  Out_channel.with_open_bin file (fun oc -> output_string oc script);
  let uri = Printf.sprintf "mongodb://ada:love%%2Flace@127.0.0.1:%d/?serverSelectionTimeoutMS=5000" port in
  let sink = Eio.Flow.buffer_sink out in
  (try Eio.Process.run (Eio.Stdenv.process_mgr env) ~stdout:sink ~stderr:sink [ "mongosh"; uri; "--quiet"; "--norc"; file ] with Eio.Io _ -> ());
  let lines = String.split_on_char '\n' (String.trim (Buffer.contents out)) in
  check_eq "what it says" ~show:(String.concat "\n") ~expected ~got:lines

let () = exit (run ())
