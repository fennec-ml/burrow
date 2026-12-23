(* Documents that do not fit their collection: what who writes them is told, and what the log. *)

open Support

let rule = d [ ("a", d [ ("$gt", i 5) ]) ]
let row n a = d [ ("_id", i n); ("a", i a) ]
let insert ?(more = []) docs = [ ("insert", s "c"); ("documents", l docs) ] @ more
let update ?(more = []) q u = d ([ ("q", q); ("u", d [ ("$set", u) ]) ] @ more)

(* the documents told of since the last time, and whether they were written *)
let told server =
  let one (e : Event.t) = match e.what with Unfit { ns; document; taken; _ } -> Some (ns, get "_id" document, get "a" document, taken) | _ -> None in
  let l = List.filter_map one (List.rev !(server.events)) in
  server.events := [];
  l

let%test_unit "a warning is told, and an error if that is wanted" =
  with_client @@ fun server run ->
  let is_told what expected = check what (told server = List.map (fun (id, a, taken) -> ("t.c", i id, i a, taken)) expected) in
  ignore (run [ ("create", s "c"); ("validator", rule); ("validationAction", s "warn") ]);
  ignore (run (insert [ row 1 1; row 2 9; row 3 2 ]));
  is_told "all are written" [ (1, 1, true); (3, 2, true) ];
  ignore (run (insert [ row 4 1 ] ~more:[ ("bypassDocumentValidation", yes) ]));
  is_told "who is not asked is not warned" [];
  ignore (run [ ("collMod", s "c"); ("validationAction", s "errorAndLog") ]);
  let answer = Client.ask (server.connect ()) ~db:"t" (insert [ row 5 9; row 6 3 ]) in
  is "one is refused" "writeErrors.0.code" (i 121) answer;
  is "one is refused" "writeErrors.0.errInfo.details.operatorName" (s "$gt") answer;
  is_told "and that is told" [ (6, 3, false) ];
  ignore (run [ ("collMod", s "c"); ("validationAction", s "error") ]);
  refused 121 (fun () -> run [ ("findAndModify", s "c"); ("query", d [ ("_id", i 2) ]); ("update", d [ ("$set", d [ ("a", i 0) ]) ]) ]);
  is_told "or not" []

let%test_unit "each statement of a command that does several says which document it was" =
  with_client @@ fun server run ->
  ignore (run [ ("create", s "c"); ("validator", rule); ("validationAction", s "errorAndLog") ]);
  ignore (run (insert [ row 1 6; row 2 7 ]));
  let updates = [ update (d [ ("_id", i 1) ]) (d [ ("a", i 1) ]); update (d []) (d [ ("a", i 2) ]) ~more:[ ("multi", yes) ] ] in
  let answer = Client.ask (server.connect ()) ~db:"t" [ ("update", s "c"); ("updates", l updates); ("ordered", no) ] in
  is "both" "writeErrors.0.errInfo.details.consideredValue" (i 1) answer;
  is "both" "writeErrors.1.errInfo.details.consideredValue" (i 2) answer;
  check "told once each" (List.map (fun (_, _, a, _) -> a) (told server) = [ i 1; i 2 ])

let%test_unit "why a document does not fit its schema" =
  let told schema doc = Misfit.info ~rule:(d [ ("$jsonSchema", d schema) ]) (d doc) |> get "details.schemaRulesNotSatisfied" in
  let same what expected got = check_eq what ~show:Bson.to_string ~expected ~got and text = d [ ("bsonType", s "string") ] in
  let number v = l [ d [ ("operatorName", s "bsonType"); ("specifiedAs", text); ("reason", s "type did not match"); ("consideredValue", i v); ("consideredType", s "int") ] ] in
  let others = [ ("properties", d [ ("n", d []) ]); ("patternProperties", d [ ("^x", d []) ]) ] in
  same "the first of the others"
    (l [ d [ ("operatorName", s "additionalProperties"); ("title", s "a name"); ("reason", s "at least one additional property did not match the subschema");
             ("failingProperty", s "b"); ("details", number 2) ] ])
    (told (others @ [ ("additionalProperties", d [ ("title", s "a name"); ("bsonType", s "string") ]) ])
       [ ("n", i 1); ("x1", i 1); ("a", s "a"); ("b", i 2); ("c", i 3) ]);
  same "all of the others"
    (l [ d [ ("operatorName", s "additionalProperties"); ("specifiedAs", d [ ("additionalProperties", no) ]); ("additionalProperties", l [ s "a"; s "b" ]) ] ])
    (told (others @ [ ("additionalProperties", no) ]) [ ("n", i 1); ("x1", i 1); ("a", s "a"); ("b", i 2) ]);
  let field rules = [ ("properties", d [ ("a", d rules) ]) ] in
  same "each with a schema of its own" (l [ d [ ("operatorName", s "items"); ("details", l [ d [ ("itemIndex", Int64 1L); ("details", number 5) ] ]) ] ])
    (get "0.propertiesNotSatisfied.0.details" (told (field [ ("items", l [ text; text; text ]) ]) [ ("a", l [ s "x"; i 5 ]) ]));
  let rules = function Bson.Array l -> List.map (get "operatorName") l | _ -> [] in
  let broken kind =
    let several = field [ ("bsonType", s kind); ("enum", l [ i 1 ]); ("minimum", i 9); ("multipleOf", i 2) ] in
    rules (get "0.propertiesNotSatisfied.0.details" (told several [ ("a", i 5) ]))
  in
  same "in this order" (l [ s "multipleOf"; s "minimum"; s "enum" ]) (l (broken "int"));
  same "a text has no minimum" (l [ s "enum"; s "bsonType" ]) (l (broken "string"))

let () = exit (run ())
