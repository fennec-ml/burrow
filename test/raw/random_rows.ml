(* Documents whose fields are mostly alike, as those of a collection are, and what can be asked of them. *)
open Random_bson

let fields = [ "a"; "b"; "c"; "x.y" ]
let any = 11
let kinds = 13

(* where the doubles are further apart than whole numbers, and where those end *)
let wide = [ 9007199254740991L; 9007199254740992L; 9007199254740993L; 9007199254740995L; 5L; -9007199254740995L; Int64.min_int; Int64.max_int ]
let wide_floats = [ 9007199254740992.; 9007199254740994.; 9007199254740996.; -9007199254740996.; 9223372036854775808.; -9223372036854775808. ]

(* a group does not have them beside its other values *)
let long = List.map (String.make 400) [ 'c'; 'd' ]

(* numbers of one kind, a few texts, or anything *)
let value = function
  | 0 -> Bson.Float (float_of_int (Random.int 9) /. 2.)
  | 1 -> Int (Random.int 9)
  | 2 -> if Random.int 5 = 0 then Float (pick [ 0.; -0.; nan; 2.; infinity; neg_infinity; 1e300; 0.1 ]) else Int (Random.int 9)
  | 3 -> if Random.int 4 = 0 then Float (pick wide_floats) else Int64 (pick wide)
  | 4 -> Date (Int64.of_int (Random.int 9))
  | 5 -> String (pick [ "a"; "b"; "a longer one, of more than eight"; pick long ])
  | 6 -> Bool (Random.bool ())
  | 7 -> Decimal128 (pick [ "19.99"; "5"; "5.00"; "0.1"; "-0.00"; "1E+3"; "-4.50"; "0.5" ])
  | 8 -> Random_numbers.(decimal (any_decimal ()))
  | 9 -> fst (Random_numbers.pair ())
  | 10 -> let a, b = Random_numbers.decimals () in Random_numbers.decimal (if Random.bool () then a else b)
  | _ -> ( match Random_bson.value 1 with Regex _ -> Null | v -> v)

let documents n =
  let kinds = List.map (fun name -> (name, Random.int kinds, Random.int 4)) fields in
  let one _ =
    let its (name, kind, all_there) =
      if all_there = 0 && Random.int 5 = 0 then None else
        let v = value (if Random.int 20 = 0 then any else kind) in
        Some (if name = "x.y" then ("x", if Random.int 30 = 0 then Bson.array [ d [ ("y", v) ]; d [ ("y", Null) ] ] else d [ ("y", v) ]) else (name, v))
    in
    d (List.filter_map its kinds)
  in
  List.init n one

(* one of the field in these documents, or next to it, or as much of another type, or of any kind *)
let near docs name =
  match Query.Path.get (pick docs) name with
  | Some v when Query.Num.is_number v && Random.int 2 = 0 -> if Random.bool () then Random_numbers.beside v else Random_numbers.typed (Option.get (Bson.as_float v))
  | Some (Array _ | Regex _) | None -> value (Random.int kinds)
  | Some v -> if Random.int 3 = 0 then value (Random.int kinds) else v

let types = [ "double"; "int"; "long"; "decimal"; "number"; "date"; "bool"; "string"; "null"; "object"; "array"; "objectId"; "minKey"; "maxKey" ]

let selector ?(fields = fields) docs =
  let condition name =
    let some () = near docs name in
    match Random.int 9 with
    | 0 -> some ()
    | 1 -> d [ ("$in", Bson.array (List.init (pick [ 1; 3; 12 ]) (fun _ -> some ()))) ]
    | 2 -> d [ ("$ne", some ()) ]
    | 3 ->
      let some = List.init 2 (fun _ -> Bson.str (pick types)) in
      pick [ Bson.Null; d [ ("$ne", Null) ]; d [ ("$exists", Bool (Random.bool ())) ]; d [ ("$type", Bson.array some) ] ]
    | 4 -> let a = some () in d [ ("$gte", a); ("$lt", some ()) ]
    | 5 -> d [ ("$not", d [ (pick [ "$gt"; "$lte" ], some ()) ]) ]
    | _ -> d [ (pick [ "$gt"; "$gte"; "$lt"; "$lte"; "$eq" ], some ()) ]
  in
  let one () = let name = pick fields in d [ (name, condition name) ] in
  match Random.int 5 with
  | 0 -> d [ ("$or", Bson.array [ one (); one () ]) ]
  | 1 -> d [ ("$and", Bson.array [ one (); one () ]) ]
  | 2 -> let name = pick fields in d [ ("$expr", d [ (pick [ "$gt"; "$eq"; "$lte"; "$ne" ], Bson.array [ Bson.str ("$" ^ name); d [ ("$literal", near docs name) ] ]) ]) ]
  | _ -> one ()

(* one of those that rank the documents of a group, or the values that they have *)
let ranked ~value field =
  let n = ("n", Bson.int (1 + Random.int 4)) and direction () = Bson.int (if Random.bool () then 1 else -1) in
  let by () = ("sortBy", d (List.sort_uniq (fun (a, _) (b, _) -> compare a b) (List.init (1 + Random.int 2) (fun _ -> (field (), direction ()))))) in
  match Random.int 5 with
  | 0 -> d [ (pick [ "$top"; "$bottom" ], d [ by (); ("output", value) ]) ]
  | 1 | 2 -> d [ (pick [ "$topN"; "$bottomN" ], d [ n; by (); ("output", value) ]) ]
  | 3 -> d [ (pick [ "$firstN"; "$lastN"; "$minN"; "$maxN" ], d [ n; ("input", value) ]) ]
  | _ ->
    let shares = Bson.array (List.init (1 + Random.int 4) (fun _ -> Bson.float (float_of_int (Random.int 11) /. 10.))) in
    if Random.bool () then d [ ("$median", d [ ("input", value); ("method", Bson.str "approximate") ]) ]
    else d [ ("$percentile", d [ ("input", value); ("p", shares); ("method", Bson.str "approximate") ]) ]

let group ?(fields = fields) () =
  let field () = Bson.str ("$" ^ pick fields) in
  let id = match Random.int 6 with 0 -> Bson.Null | 1 | 2 -> d [ ("p", field ()); ("q", field ()) ] | _ -> field () in
  let of_what kind = if List.mem kind [ "$sum"; "$avg" ] || Random.int 6 > 0 then field () else Bson.str "$$ROOT" in
  let kinds = [ "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last"; "$push"; "$addToSet"; "$stdDevPop"; "$stdDevSamp" ] in
  let fold n =
    let kind = pick kinds in
    (Printf.sprintf "f%d" n, if Random.int 4 = 0 then ranked ~value:(of_what "$first") (fun () -> pick fields) else d [ (kind, of_what kind) ])
  in
  d [ ("$group", d (("_id", id) :: ("n", d [ ("$sum", Bson.int 1) ]) :: List.init (Random.int 5) fold)) ]
