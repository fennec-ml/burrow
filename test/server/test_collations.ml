(* How texts are compared, as a client says it: whole commands that a real mongod was asked, see collations.txt in ../conformance. What
   it says of a refusal in words is not in there. *)
open Support

let () = Burrow_text.install ()
let%test_unit "as a real mongod answers" = as_recorded "collations"

let%test_unit "in which words it refuses" =
  with_client (fun _ run ->
      let any_case = ("collation", d [ ("locale", s "en"); ("strength", i 2) ]) and other = ("collation", d [ ("locale", s "de_XX@x") ]) in
      let index name options = run [ ("createIndexes", s "c"); ("indexes", l [ d ([ ("key", d [ ("name", i 1) ]); ("name", s name); any_case ] @ options) ]) ] in
      let insert doc = run [ ("insert", s "c"); ("documents", l [ doc ]) ] in
      let refused what code text f =
        let is_so = function Query.Refused.Refused (c, why) -> c = code && String.equal text why | _ -> false in
        check_raises what is_so (fun () -> ignore (f ()))
      in
      refused "a name that is none" 2 {|Field 'locale' is invalid in: { locale: "de_XX@x" }. Did you mean 'de'?|} (fun () -> run [ ("find", s "c"); other ]);
      refused "an order that is not here" 72 "Burrow does not have the order zh@collation=zhuyin" (fun () ->
          run [ ("find", s "c"); ("collation", d [ ("locale", s "zh@collation=zhuyin") ]) ]);
      ignore (index "name" [ ("unique", yes) ]);
      refused "the same index by another name" 85 "Index already exists with a different name: name" (fun () -> index "other" [ ("unique", yes) ]);
      ignore (insert (d [ ("name", s "ada") ]));
      is "a name that is there" "writeErrors.0.errmsg"
        (s
           ({|E11000 duplicate key error collection: t.c index: name collation: { locale: "en", caseLevel: false, caseFirst: "off", strength: 2, numericOrdering: false, |}
          ^ {|alternate: "non-ignorable", maxVariable: "punct", normalization: false, backwards: false, version: "57.1" } dup key: { name: "CollationKey(0x292f290107)" }|}))
        (insert (d [ ("name", s "ADA") ]));
      ignore (run [ ("create", s "v"); ("viewOn", s "c"); ("pipeline", l []); any_case ]);
      refused "a view in another order" 167 "Cannot override a view's default collation" (fun () -> run [ ("find", s "v"); ("collation", d [ ("locale", s "en") ]) ]))

let%test_unit "an index has no symbols, and is not asked for one" =
  with_client (fun _ run ->
      ignore (run [ ("create", s "c"); ("collation", d [ ("locale", s "en"); ("strength", i 2) ]) ]);
      let find what = run [ ("find", s "c"); ("filter", d [ ("a", what) ]) ] in
      ignore (run [ ("insert", s "c"); ("documents", l [ d [ ("a", s "x") ] ]) ]);
      let found what = check_eq "it is found" ~show:string_of_int ~expected:1 ~got:(List.length (batch (find what))) in
      found (Symbol "x");
      ignore (run [ ("createIndexes", s "c"); ("indexes", l [ d [ ("key", d [ ("a", i 1) ]); ("name", s "a") ] ]) ]);
      found (s "X");
      List.iter (fun what -> refused 201 (fun () -> find what)) [ Symbol "x"; d [ ("$in", l [ s "x"; Symbol "y" ]) ]; d [ ("$gt", Symbol "a") ] ])
