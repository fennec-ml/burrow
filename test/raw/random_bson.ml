(* Values that are close to one another, of every type, and selectors about them. *)

let pick l = List.nth l (Random.int (List.length l))
let text () =
  pick
    [ ""; "a"; "b"; "ab"; "abc"; "abcdefg"; "abcdefgh"; "abcdefghi"; "\000"; "a\000"; "Köln"; "z"; String.make 40 'y'; String.make 2000 'y';
      "A"; "aB"; "a-b"; "ch"; "cH"; "c\u{30c}"; "h"; "KÖLN"; "a10"; "a9"; String.make 40 'Y' ]

let long () = Int64.add (pick [ 9007199254740992L; Int64.max_int; Int64.min_int; -9007199254740993L; 0L; 5L ]) (Int64.of_int (Random.int 5 - 2))

let number () : Bson.t =
  match Random.int 5 with
  | 0 | 1 -> Int (pick [ -1; 0; 1; 2; 3; 5; 0x7fffffff; -0x80000000 ])
  | 2 -> Int64 (long ())
  | 3 -> Float (pick [ nan; infinity; neg_infinity; 0.; -0.; 0.1; 5e-324; 1e300; 9007199254740992.; 9.2233720368547758e18; 2.; 2.5; 5. ])
  | _ -> if Random.int 4 = 0 then Decimal128 (pick [ "0.1"; "5"; "9007199254740993"; "NaN"; "Infinity"; "1E+400" ]) else Float (float_of_int (Random.int 9 - 4) /. 2.)

let names = [ "a"; "b"; "c"; "k"; "0"; "1"; "seven77"; "eighty88"; "a name that is longer than eight"; "" ]

let rec value depth : Bson.t =
  match Random.int (if depth = 0 then 16 else 22) with
  | 0 -> Null
  | 1 -> pick [ Bson.Min_key; Max_key ]
  | 2 | 3 | 4 | 5 -> number ()
  | 6 | 7 | 8 -> String (text ())
  | 9 -> Object_id (String.make 24 (pick [ '0'; 'a'; 'f' ]))
  | 10 -> Bool (Random.bool ())
  | 11 -> Date (Int64.of_int (Random.int 5 - 2))
  | 12 -> Timestamp { t = pick [ 0; 1; 0xffffffff ]; i = Random.int 3 }
  | 13 -> Binary { subtype = Random.int 3; data = text () }
  | 14 -> if Random.int 4 = 0 then Regex { pattern = "a"; options = pick [ ""; "i" ] } else Symbol (text ())
  | 15 -> if Random.int 4 = 0 then Code_with_scope ("a", [ ("b", number ()) ]) else Code (text ())
  | 16 | 17 | 18 -> Array (List.init (Random.int 4) (fun _ -> value (depth - 1)))
  | _ -> document (depth - 1)

and document depth : Bson.t = Document (List.init (Random.int 5) (fun _ -> (pick names, value depth)))

let path () = match Random.int 5 with 0 | 1 | 2 -> pick names | 3 -> pick names ^ "." ^ pick names | _ -> String.concat "." (List.init 3 (fun _ -> pick names))
let d = Bson.doc

let rec operator depth : string * Bson.t =
  match Random.int 18 with
  | 0 | 1 -> ("$eq", value 1)
  | 2 -> ("$gt", value 1)
  | 3 -> ("$gte", value 1)
  | 4 -> ("$lt", value 1)
  | 5 -> ("$lte", value 1)
  | 6 -> ("$ne", value 1)
  | 7 -> ("$in", Array (List.init (Random.int 5) (fun _ -> value 1)))
  | 8 -> ("$nin", Array (List.init (Random.int 5) (fun _ -> value 0)))
  | 9 -> ("$exists", Bool (Random.bool ()))
  | 10 -> ("$type", Array [ pick [ Bson.String "number"; String "string"; String "null"; Int (-1); Int 127; String "object"; String "array"; String "bool"; String "long" ] ])
  | 11 -> ("$size", Int (Random.int 4))
  | 12 -> ("$mod", Array [ pick [ Bson.Int 2; Int (-1); Int64 3L; Float 2.5 ]; Int (Random.int 3) ])
  | 13 -> (pick [ "$bitsAllSet"; "$bitsAnySet"; "$bitsAllClear"; "$bitsAnyClear" ], pick [ Bson.Int 5; Array [ Int 0; Int 9 ]; Array [ Int 64 ]; Int 0 ])
  | 14 -> ("$regex", String (pick [ "^a"; "b"; "abc"; "a.c"; "^"; "K" ]))
  | 15 -> ("$all", Array (List.init (1 + Random.int 2) (fun _ -> value 0)))
  | 16 when depth > 0 -> ("$elemMatch", if Random.bool () then d [ operator (depth - 1) ] else selector (depth - 1))
  | _ when depth > 0 -> ("$not", d [ operator (depth - 1) ])
  | _ -> ("$eq", number ())

and clause depth : string * Bson.t = (path (), if Random.int 4 = 0 then value 2 else d (List.init (1 + Random.int 2) (fun _ -> operator depth)))

(* what compares a path with a constant, on either side, and other things *)
and expression depth : Bson.t =
  let some () = Bson.Array (List.init (Random.int 4) (fun _ -> expression (depth - 1))) in
  let field = Bson.String ("$" ^ path ()) and constant v = d [ ("$literal", v) ] in
  match Random.int 12 with
  | 0 | 1 when depth > 0 -> d [ ("$and", some ()) ]
  | 2 | 3 when depth > 0 -> d [ ("$or", some ()) ]
  | 4 -> d [ ("$not", Array [ field ]) ]
  | 5 | 6 -> d [ ("$in", Array [ field; constant (Array (List.init (Random.int 5) (fun _ -> value 1))) ]) ]
  | _ ->
    let operator = pick [ "$eq"; "$eq"; "$ne"; "$lt"; "$lte"; "$gt"; "$gte" ] and other = constant (value 2) in
    d [ (operator, Array (if Random.bool () then [ field; other ] else [ other; field ])) ]

and schema depth : Bson.t =
  if depth = 0 && Random.int 4 = 0 then d [] else
  let some () = Bson.Array (List.init (1 + Random.int 2) (fun _ -> schema (depth - 1))) in
  let keyword () : string * Bson.t =
    match Random.int (if depth = 0 then 5 else 9) with
    | 0 -> ("required", Array (List.sort_uniq compare (List.init (1 + Random.int 2) (fun _ -> Bson.String (path ())))))
    | 1 -> ("bsonType", String (pick [ "number"; "string"; "object"; "array" ]))
    | 2 -> (pick [ "minimum"; "maximum" ], Int (Random.int 3))
    | 3 -> ("maxProperties", Int (Random.int 5))
    | 4 | 5 -> ("properties", d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (Random.int 3) (fun _ -> (path (), schema (max 0 (depth - 1)))))))
    | 6 | 7 -> (pick [ "allOf"; "anyOf"; "oneOf" ], some ())
    | _ -> ("not", schema (depth - 1))
  in
  d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (1 + Random.int 2) (fun _ -> keyword ())))

and selector depth : Bson.t =
  match if depth = 0 then Random.int 5 else Random.int 10 with
  | 9 when Random.int 4 = 0 -> d [ ("$jsonSchema", schema depth) ]
  | 4 -> d [ ("$expr", expression depth) ]
  | 5 -> d [ ("$or", Array (List.init (1 + Random.int 3) (fun _ -> selector (depth - 1)))) ]
  | 6 -> d [ ("$nor", Array (List.init (1 + Random.int 2) (fun _ -> selector (depth - 1)))) ]
  | 7 -> d [ ("$and", Array [ selector (depth - 1); selector (depth - 1) ]) ]
  | _ -> d (List.init (Random.int 3) (fun _ -> clause depth))
