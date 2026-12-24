(* What is said of specifications of indexes, word for word, and what becomes of them. *)
open Support

let kinds =
  [ ("series", [ ("timeseries", d [ ("timeField", s "t"); ("metaField", s "m") ]) ]);
    ("clustered", [ ("clusteredIndex", d [ ("key", d [ ("_id", i 1) ]); ("unique", yes); ("name", s "own") ]) ]);
    ("french", [ ("collation", d [ ("locale", s "fr") ]) ]) ]

(* without what is another one each time *)
let words why =
  let b = Buffer.create 256 and n = String.length why in
  let is_uuid part = part.[8] = '-' && part.[13] = '-' && String.for_all (function '0' .. '9' | 'a' .. 'f' | '-' -> true | _ -> false) part in
  let rec go i =
    if i + 36 <= n && is_uuid (String.sub why i 36) then begin Buffer.add_string b "<uuid>"; go (i + 36) end
    else if i < n then begin Buffer.add_char b why.[i]; go (i + 1) end
  in
  go 0;
  Buffer.contents b

let%test_unit "as a real mongod answers" =
  with_server (fun server ->
      let run = Client.run (server.connect ()) ~db:"conformance" in
      let answer q =
        let on = Option.value ~default:"plain" (Bson.get_string q "on") and part name = Option.value ~default:[] (Bson.get_list q name) in
        let make specs = ignore (run [ ("createIndexes", s on); ("indexes", l specs) ]) in
        if on <> "none" then ignore (run (("create", s on) :: Option.value ~default:[] (List.assoc_opt on kinds)));
        if part "docs" <> [] then ignore (run [ ("insert", s on); ("documents", l (part "docs")) ]);
        if part "there" <> [] then make (part "there");
        let answer =
          match make (part "ask") with
          | () -> l (batch (run [ ("listIndexes", s on) ]))
          | exception Query.Refused.Refused (code, why) -> d [ ("error", i code); ("says", s (words why)) ]
        in
        ignore (run [ ("drop", s on) ]);
        answer
      in
      Option.iter fail (Answers.differences (Answers.ask "specifications" answer)))
