(* A time series as MongoDB's tools copy it: with rawData, in the buckets of a mongod. *)
open Burrow
open Support

let%test_unit "as a real mongod answers" = as_recorded "buckets"

let at n = Bson.Date (Int64.of_int (1_700_000_000_000 + (1000 * n)))
let series ?(name = "series") () : (string * Bson.t) list = [ ("create", s name); ("timeseries", d [ ("timeField", s "at"); ("metaField", s "of") ]) ]
let into name docs : (string * Bson.t) list = [ ("insert", s name); ("documents", l docs); ("ordered", no); ("bypassEmptyTsReplacement", yes) ]
let raw = ("rawData", yes)

(* as mongodump and mongorestore do *)
let copy run ~from ~into:name =
  let rec go answer =
    (match batch answer with [] -> () | docs -> is "all are taken" "writeErrors" Null (run (into name docs @ [ raw ])));
    match cursor answer with Int64 0L -> () | id -> go (run [ ("getMore", id); ("collection", s from) ])
  in
  go (run [ ("find", s from); ("filter", d []); raw; ("batchSize", i 2) ])

let measured n : Bson.t =
  let v : Bson.t = match n mod 7 with 0 -> String "x" | 1 -> Null | 2 -> d [ ("deep", l [ i n ]) ] | _ -> Float (float_of_int n /. 4.) in
  d ([ ("at", at n); ("_id", i n) ] @ (if n mod 5 = 0 then [] else [ ("v", v) ]) @ if n mod 3 = 0 then [] else [ ("of", i (n mod 4)) ])

let%test_unit "all of a series is copied, and nothing twice" =
  with_client (fun _ run ->
      ignore (run (series ()));
      ignore (run (series ~name:"copy" ()));
      ignore (run (into "series" (List.init 2000 measured)));
      copy run ~from:"series" ~into:"copy";
      let found name = batch (run [ ("find", s name); ("sort", d [ ("at", i 1) ]); ("batchSize", i 3000) ]) in
      check_eq "every one" ~show:(fun l -> string_of_int (List.length l)) ~equal:(List.equal Bson.same) ~expected:(found "series") ~got:(found "copy");
      let one = List.hd (batch (run [ ("find", s "series"); ("limit", i 1); raw ])) in
      is "a bucket that is there" "writeErrors.0.code" (i 11000) (run (into "copy" [ one ] @ [ raw ]));
      is "is not there twice" "n" (i 2000) (run [ ("count", s "copy") ]);
      let stats = run [ ("collStats", s "copy") ] in
      is "its size tells how many buckets there are" "timeseries.bucketCount" (get "n" (run [ ("count", s "copy"); raw ])) stats;
      is "and does not call them documents" "count" Null stats)

let%test_unit "what is no such bucket" =
  with_client (fun _ run ->
      ignore (run (series ()));
      let insert doc = run (into "series" [ doc ] @ [ raw ]) in
      let refused what doc = is what "writeErrors.0.code" (i 121) (insert doc) in
      let bucket ?(id = Bson.oid "6553f0ec0000000000000001") ?(version = 1) data =
        let control = d [ ("version", i version); ("min", d [ ("at", at 0) ]); ("max", d [ ("at", at 1) ]) ] in
        d [ ("_id", id); ("control", control); ("meta", s "door"); ("data", d data) ]
      in
      let times = ("at", d [ ("0", at 0); ("1", at 1) ]) in
      refused "a column that is none, with the number on which mongorestore goes on with the others" (bucket ~version:2 [ ("at", s "packed") ]);
      refused "or is compressed in a way that is not known" (bucket ~version:2 [ ("at", Binary { subtype = 7; data = "\240" }) ]);
      refused "a version that nobody knows" (bucket ~version:4 [ times ]);
      refused "without a time" (bucket [ ("v", d [ ("0", i 1) ]) ]);
      refused "with a time that is none" (bucket [ ("at", d [ ("0", i 1) ]) ]);
      refused "with a value that has none" (bucket [ times; ("v", d [ ("7", i 1) ]) ]);
      refused "with another id" (bucket ~id:(i 1) [ times ]);
      refused "anything" (d [ ("a", i 1) ]);
      is "and nothing of them is there" "n" (i 0) (run [ ("count", s "series") ]);
      is "a measurement goes in as it is" "n" (i 1) (insert (measured 1));
      Support.refused 72 (fun () -> run [ ("findAndModify", s "series"); ("query", d []); ("remove", yes); raw ]);
      is "nor are they changed" "writeErrors.0.code" (i 72) (run [ ("delete", s "series"); ("deletes", l [ d [ ("q", d []); ("limit", i 0) ] ]); raw ]))

(* one time, and then blocks that say that it is the same again, 1920 times each *)
let again blocks = "\009\000" ^ String.make 8 '\000' ^ String.concat "" (List.init blocks (fun _ -> "\128\255" ^ String.make 7 '\000')) ^ "\000"

let%test_unit "a few bytes do not become as many measurements as they like" =
  with_client (fun _ run ->
      ignore (run (series ()));
      let bucket blocks =
        let control = d [ ("version", i 2); ("min", d [ ("at", Date 0L) ]); ("max", d [ ("at", Date 0L) ]) ] in
        d [ ("_id", Bson.oid "000000000000000000000001"); ("control", control); ("data", d [ ("at", Binary { subtype = 7; data = again blocks }) ]) ]
      in
      is "ten times what a mongod puts into one is too much" "writeErrors.0.code" (i 121) (run (into "series" [ bucket 1000 ] @ [ raw ]));
      is "what it can have is taken" "n" (i 1) (run (into "series" [ bucket 5 ] @ [ raw ]));
      is "with all that is in it" "n" (i 9601) (run [ ("count", s "series") ]))

let%test_unit "a plan tells how far in time the buckets are read" =
  with_client (fun _ run ->
      ignore (run (series ()));
      ignore (run (into "series" (List.init 2000 measured)));
      let planned filter = get "queryPlanner.winningPlan" (run [ ("explain", d [ ("find", s "series"); ("filter", d filter) ]); ("verbosity", s "queryPlanner") ]) in
      let time = ("at", d [ ("$gte", at 1000); ("$lt", at 1010) ]) in
      let is_bounded what plan =
        match get "inputStage.indexBounds._id" plan with
        | Array [ String bounds ] ->
          let whole = String.starts_with ~prefix:"[new Date(1699" bounds && String.ends_with ~suffix:"new Date(1700001010001))" bounds in
          check (what ^ ": " ^ bounds) whole
        | other -> fail (what ^ ": " ^ Bson.to_string other)
      in
      is_bounded "all of a time" (planned [ time ]);
      let of_one = planned [ time; ("of", i 2); ("_id", i 1) ] in
      is_bounded "of one place" of_one;
      is "the place" "inputStage.indexBounds.meta" (l [ s "[2, 2]" ]) of_one;
      check "and what is asked of each measurement is told" (match get "filter.$and" of_one with Array all -> List.length all = 4 | _ -> false))

let () = exit (run ())
