(* Documents with lists and other documents in them, and expressions about them that mostly make sense: numbers are added, and dates are compared with dates. *)
open Random_bson

type kind = Number | Truth | Text | Date | List | Object

let s = Bson.str
let kinds = [ Number; Truth; Text; Date; List; Object ]

(* ---- documents ------------------------------------------------------------------------------------ *)

let small () : Bson.t =
  match Random.int 12 with
  | 0 | 1 | 2 -> Int (Random.int 9)
  | 3 -> Int64 (Int64.of_int (Random.int 9))
  | 4 | 5 | 6 -> Float (float_of_int (Random.int 40) /. 8.)
  | 7 -> Float (float_of_int (Random.int 10_000) /. 100.)
  | 8 -> Int (-Random.int 100)
  | 9 -> Decimal128 (pick [ "19.99"; "5"; "5.00"; "0.1"; "-0.00"; "1E+3"; "-4.50" ])
  | _ -> number ()

let text () = Bson.String (match Random.int 4 with 0 -> text () | _ -> pick [ "paid"; "open"; "late"; "a"; "p" ])
let date () = Bson.Date (match Random.int 9 with 0 -> long () | _ -> Int64.of_int (1_700_000_000_000 + (86_400_000 * Random.int 400)))

let rec of_kind = function
  | Number -> small ()
  | Truth -> Bson.Bool (Random.bool ())
  | Text -> text ()
  | Date -> date ()
  | List -> let kind = pick kinds in Array (List.init (Random.int 5) (fun _ -> of_kind (if Random.int 9 = 0 then pick kinds else if kind = List then Number else kind)))
  | Object -> item ()

(* mostly there, and of this kind *)
and fields names =
  let one (name, kind) =
    match Random.int 16 with
    | 0 -> None
    | 1 -> Some (name, Bson.Null)
    | 2 -> Some (name, value 1)
    | _ -> Some (name, of_kind kind)
  in
  d (List.filter_map one names)

and item () = fields [ ("p", Number); ("q", Number); ("t", Text); ("on", Date) ]

let items () = Bson.Array (List.init (match Random.int 20 with 0 -> 300 | _ -> Random.int 6) (fun _ -> if Random.int 40 = 0 then value 1 else item ()))

(* In some of the lists there is more of everything, and in few documents all numbers are doubles, as they are in most of all. *)
let document () =
  let doc =
    fields
      [ ("n", Number); ("m", Number); ("k", Number); ("f", Truth); ("s", Text); ("w", Date); ("v", Date); ("l", List); ("g", List); ("o", Object); ("r", Object) ]
  in
  match doc with
  | Document fields when Random.int 9 > 0 -> d (fields @ [ ("items", items ()) ] @ if Random.int 3 = 0 then [ ("deep", Bson.array [ d [ ("items", items ()) ]; d [ ("items", item ()) ] ]) ] else [])
  | doc -> doc

let documents n =
  let doubles = Random.bool () in
  let rec as_double (v : Bson.t) : Bson.t =
    match v with
    | Int n -> Float (float_of_int n +. 0.25)
    | Array l -> Array (List.map as_double l)
    | Document fields -> Document (List.map (fun (name, v) -> (name, as_double v)) fields)
    | v -> v
  in
  List.init n (fun _ -> let doc = document () in if doubles then as_double doc else doc)

(* ---- expressions ----------------------------------------------------------------------------------- *)

let call op args = d [ (op, Bson.array args) ]
let alone op arg = d [ (op, arg) ]

let units = [ "year"; "quarter"; "month"; "week"; "day"; "hour"; "minute"; "second"; "millisecond" ]
let parts_of_date =
  [ "$year"; "$month"; "$dayOfMonth"; "$hour"; "$minute"; "$second"; "$millisecond"; "$dayOfWeek"; "$dayOfYear"; "$week"; "$isoWeek"; "$isoWeekYear"; "$isoDayOfWeek" ]

(* a small Linux knows none of them by name *)
let those_known = List.filter (fun name -> match Query.Calendar.zone name with _ -> true | exception Query.Refused.Refused _ -> false)
let zones = those_known [ "UTC"; "GMT"; "+01:00"; "-0330"; "America/New_York"; "Europe/Berlin" ]
let zoned op parts = alone op (d (parts @ if Random.int 3 = 0 then [] else [ ("timezone", s (pick zones)) ]))

(* [vars]: names with what they mostly are *)
let rec expression vars kind depth : Bson.t =
  let kind = if Random.int 25 = 0 then pick kinds else kind in
  let go = expression vars in
  let some least most kind = List.init (least + Random.int (most - least + 1)) (fun _ -> go kind (depth - 1)) in
  let one kind = go kind (depth - 1) in
  if depth = 0 || Random.int 6 = 0 then leaf vars kind
  else
    match Random.int 12 with
    | 0 -> call "$cond" [ one Truth; one kind; one kind ]
    | 1 ->
      let branch _ = d [ ("case", one Truth); ("then", one kind) ] in
      alone "$switch" (d (("branches", Bson.array (List.init (1 + Random.int 3) branch)) :: if Random.int 5 = 0 then [] else [ ("default", one kind) ]))
    | 2 -> call "$ifNull" (some 2 3 kind)
    | 3 ->
      let name = pick [ "x"; "y"; "z" ] and its = pick kinds in
      let vars_ = (name, its) :: if Random.bool () then [ ("u", Number) ] else [] in
      let vars_ = List.map (fun (name, kind) -> ((name, kind), one kind)) vars_ in
      alone "$let" (d [ ("vars", d (List.map (fun ((name, _), e) -> (name, e)) vars_)); ("in", expression (List.map fst vars_ @ vars) kind (depth - 1)) ])
    | _ -> (
      match kind with
      | Number -> number vars depth
      | Truth -> truth vars depth
      | Date -> (
        match Random.int 4 with
        | 0 -> call "$add" (List.map (fun (_, e) -> e) (List.sort compare [ (Random.bits (), one Date); (Random.bits (), one Number) ]))
        | 1 -> call "$subtract" [ one Date; one Number ]
        | _ ->
          let size = if Random.bool () then [] else [ ("binSize", Bson.Int (1 + Random.int 9)) ] and start = if Random.bool () then [] else [ ("startOfWeek", s "mon") ] in
          zoned "$dateTrunc" ([ ("date", one Date); ("unit", s (pick units)) ] @ size @ start))
      | Text -> (
        match Random.int 5 with
        | 0 -> call "$concat" (some 1 3 Text)
        | 1 | 2 ->
          let format = match Random.int 3 with 0 -> [] | 1 -> [ ("format", s "%d.%m.%Y %H:%M %z") ] | _ -> [ ("format", s "%G-W%V") ] in
          zoned "$dateToString" ((("date", one Date) :: format) @ if Random.bool () then [] else [ ("onNull", one Text) ])
        | _ -> alone "$type" (one (pick kinds)))
      | Object -> (
        match Random.int 6 with
        | 0 -> alone "$first" (one List)
        | 1 -> s "$$ROOT"
        | 2 -> alone "$mergeObjects" (Bson.array (some 1 2 Object))
        | _ -> d (List.init (1 + Random.int 3) (fun k -> (pick [ "p"; "q"; "t"; "on"; "a" ] ^ (if k = 0 then "" else string_of_int k), one (pick kinds)))))
      | List -> list vars depth)

and leaf vars kind =
  let fields =
    match kind with
    | Number -> [ "n"; "m"; "k"; "o.p"; "r.q"; "l"; "deep.items.p" ]
    | Truth -> [ "f"; "n" ]
    | Text -> [ "s"; "o.t" ]
    | Date -> [ "w"; "v"; "o.on" ]
    | List -> [ "l"; "g"; "items"; "items.p"; "items.q"; "items.t"; "deep.items.q"; "deep.items" ]
    | Object -> [ "o"; "r"; "deep" ]
  in
  match List.filter (fun (_, its) -> its = kind || its = Object) vars with
  | _ :: _ as vars when Random.int 3 > 0 ->
    let name, its = pick vars in
    s ("$$" ^ name ^ if its = kind then "" else match kind with Number -> pick [ ".p"; ".q" ] | Text -> ".t" | Date -> ".on" | _ -> ".x")
  | _ -> if Random.int 4 = 0 then alone "$literal" (of_kind kind) else s ("$" ^ pick fields)

and number vars depth =
  let one kind = expression vars kind (depth - 1) in
  let some least most kind = List.init (least + Random.int (most - least + 1)) (fun _ -> one kind) in
  match Random.int 34 with
  | 0 | 1 | 2 -> call "$add" (some 1 4 Number)
  | 3 | 4 | 5 -> call "$multiply" (some 1 4 Number)
  | 6 | 7 -> call "$subtract" [ one Number; one Number ]
  | 8 -> call "$subtract" [ one Date; one Date ]
  | 9 | 10 -> call "$divide" [ one Number; one Number ]
  | 11 -> call "$mod" [ one Number; one Number ]
  | 12 | 13 ->
    let op =
      pick
        [ "$abs"; "$ceil"; "$floor"; "$sqrt"; "$exp"; "$ln"; "$log10"; "$sigmoid"; "$sin"; "$cos"; "$tan"; "$asin"; "$acos"; "$atan"; "$sinh"; "$cosh"; "$tanh";
          "$asinh"; "$acosh"; "$atanh"; "$degreesToRadians"; "$radiansToDegrees" ]
    in
    alone op (one Number)
  | 14 -> call (pick [ "$round"; "$trunc" ]) (one Number :: (match Random.int 4 with 0 -> [] | 1 -> [ one Number ] | _ -> [ Bson.Int (Random.int 6 - 2) ]))
  | 15 -> call (pick [ "$log"; "$pow"; "$atan2" ]) [ one Number; one Number ]
  | 16 -> call "$cmp" (let kind = pick kinds in [ one kind; one kind ])
  | 17 -> alone "$size" (one List)
  | 18 -> alone "$bsonSize" (one Object)
  | 19 -> call "$arrayElemAt" [ one List; (if Random.int 3 = 0 then one Number else Int (Random.int 6 - 3)) ]
  | 20 -> alone (pick [ "$first"; "$last" ]) (one List)
  | 21 -> alone "$getField" (d [ ("field", if Random.int 3 = 0 then one Text else s (pick [ "p"; "q"; "n" ])); ("input", one Object) ])
  | 22 -> call (pick [ "$sum"; "$avg"; "$min"; "$max"; "$stdDevPop"; "$stdDevSamp" ]) (some 2 4 Number)
  | 23 | 24 | 25 | 26 -> alone (pick [ "$sum"; "$sum"; "$avg"; "$min"; "$max"; "$stdDevPop"; "$stdDevSamp" ]) (one List)
  | 27 -> alone (pick parts_of_date) (one Date)
  | 28 | 29 -> zoned (pick parts_of_date) [ ("date", one Date) ]
  | 30 -> zoned "$dateDiff" [ ("startDate", one Date); ("endDate", one Date); ("unit", s (pick units)) ]
  | _ ->
    let its = pick [ Number; Object ] in
    let inner = ("this", its) :: ("value", Number) :: vars in
    let body = if Random.int 3 = 0 then expression inner Number (depth - 1) else call (pick [ "$add"; "$multiply"; "$max" ]) [ s "$$value"; expression inner Number (depth - 1) ] in
    alone "$reduce" (d [ ("input", list_of vars its (depth - 1)); ("initialValue", if Random.bool () then Int 0 else one Number); ("in", body) ])

and truth vars depth =
  let one kind = expression vars kind (depth - 1) in
  let some least most kind = List.init (least + Random.int (most - least + 1)) (fun _ -> one kind) in
  match Random.int 14 with
  | 0 | 1 | 2 | 3 | 4 ->
    let kind = pick (Number :: kinds) in
    call (pick [ "$eq"; "$ne"; "$gt"; "$gte"; "$lt"; "$lte" ]) [ one kind; one kind ]
  | 5 -> call "$and" (some 0 3 Truth)
  | 6 -> call "$or" (some 0 3 Truth)
  | 7 -> call "$not" [ one Truth ]
  | 8 -> alone (pick [ "$isNumber"; "$isArray" ]) (one (pick kinds))
  | 9 | 10 ->
    let kind = pick kinds in
    call "$in" [ one kind; (if Random.bool () then alone "$literal" (Bson.array (List.init (Random.int 12) (fun _ -> of_kind kind))) else one List) ]
  | 11 -> call (pick [ "$anyElementTrue"; "$allElementsTrue" ]) [ one List ]
  | _ -> call (pick [ "$eq"; "$gt"; "$lte" ]) [ one Number; alone "$literal" (small ()) ]

(* mostly with such elements *)
and list_of vars kind depth =
  if Random.int 3 = 0 then list vars (Int.max 1 depth) else s ("$" ^ pick (if kind = Object then [ "items"; "deep.items" ] else [ "l"; "g"; "items.p"; "items.q" ]))

and list vars depth =
  let one kind = expression vars kind (depth - 1) in
  let its = pick [ Number; Object; Object ] and name = pick [ "this"; "x"; "y" ] in
  let inner = (name, its) :: (if Random.int 4 = 0 then [ ("IDX", Number) ] else []) @ vars in
  let called = if name = "this" then [] else [ ("as", s name) ] in
  match Random.int 9 with
  | 0 | 1 -> Array (List.init (Random.int 4) (fun _ -> one (pick kinds)))
  | 2 | 3 | 4 -> alone "$map" (d ([ ("input", list_of vars its (depth - 1)) ] @ called @ [ ("in", expression inner (pick kinds) (depth - 1)) ]))
  | 5 | 6 | 7 -> alone "$filter" (d ([ ("input", list_of vars its (depth - 1)) ] @ called @ [ ("cond", expression inner Truth (depth - 1)) ]))
  | _ -> call (pick [ "$concatArrays"; "$slice" ]) [ one List; (if Random.bool () then one List else Int 2) ]

let one_of kind vars = expression vars kind (1 + Random.int 3)
let expression ?(vars = []) () = expression vars (pick (Number :: Number :: Truth :: kinds)) (1 + Random.int 4)

let folds any =
  let kinds = [ "$sum"; "$sum"; "$avg"; "$min"; "$max"; "$first"; "$last"; "$push"; "$addToSet"; "$stdDevPop"; "$stdDevSamp" ] in
  let fold n = (Printf.sprintf "f%d" n, d [ (pick kinds, any ()) ]) in
  List.init (1 + Random.int 4) fold

(* by expressions, and with folds of some, which can come to anything *)
let group ?vars () =
  let any = expression ?vars in
  let id =
    match Random.int 9 with
    | 0 -> Bson.Null
    | 1 -> d [ ("x", any ()) ]
    | 2 | 3 -> d [ ("x", any ()); ("y", s "$s") ]
    | 4 -> d [ ("x", d [ ("y", any ()) ]) ]
    | 5 -> d [ ("x", any ()); ("y", any ()); ("z", any ()) ]
    | _ -> any ()
  in
  d [ ("$group", d (("_id", id) :: folds any)) ]

(* the same by where something lies between some bounds *)
let bucket vars =
  let kind = pick [ Number; Number; Text; Date ] in
  let bounds = List.sort_uniq Bson.compare (List.init (2 + Random.int 5) (fun _ -> of_kind kind)) in
  let default = match Random.int 3 with 0 -> [] | 1 -> [ ("default", Bson.Null) ] | _ -> [ ("default", Bson.Max_key) ] in
  alone "$bucket" (d ([ ("groupBy", one_of kind vars); ("boundaries", Bson.array bounds) ] @ default @ [ ("output", d (folds (expression ~vars))) ]))

(* ---- stages in front of a group -------------------------------------------------------------------------- *)

(* What a stage makes has a name of its own, or takes the place of something, which can be in another document or in an array of them. *)
let made =
  [ ("x", Number); ("y", Number); ("z", Text); ("q", Object); ("n", Number); ("s", Text); ("w", Date); ("o", Object); ("l", List);
    ("o.p", Number); ("o.x", Number); ("r.t", Text); ("x.y", Number); ("o.q.a", Number); ("r.q", Number); ("items.p", Number); ("items.x", Truth);
    ("f.x", Number) ]

let kept = [ "n"; "m"; "k"; "f"; "s"; "w"; "l"; "o"; "r"; "o.p"; "o.t"; "r.q"; "items"; "items.p"; "deep"; "x"; "y"; "q" ]
let some_of all n = List.sort_uniq compare (List.init (1 + Random.int n) (fun _ -> pick all))

(* What a selector asks: often of what a stage has made, or of something in it or beside it, and also of single elements. *)
let asked =
  [ ("n", Number); ("k", Number); ("s", Text); ("w", Date); ("f", Truth); ("o.p", Number); ("o.t", Text); ("o.x", Number); ("o.q", Number); ("r.t", Text);
    ("r.q", Number); ("q.p", Number); ("q.t", Text); ("x.y", Number); ("x.a", Number); ("p", Number); ("t", Text); ("l", Number); ("l.0", Number);
    ("o", Object); ("items.p", Number); ("items.x", Truth); ("items.0.p", Number); ("items.1", Object); ("deep.items.q", Number); ("deep.0.items.t", Text) ]

let condition kind : Bson.t =
  let value () = match Random.int 12 with 0 -> value 1 | 1 -> Bson.Null | _ -> of_kind kind in
  match Random.int 16 with
  | 0 | 1 -> value ()
  | 2 | 3 | 4 | 5 | 6 -> d [ (pick [ "$gt"; "$gte"; "$lt"; "$lte" ], value ()) ]
  | 7 -> d [ ("$gte", value ()); ("$lt", value ()) ]
  | 8 -> d [ ("$ne", value ()) ]
  | 9 -> d [ (pick [ "$in"; "$nin" ], Bson.array (List.init (Random.int 5) (fun _ -> value ()))) ]
  | 10 -> d [ ("$exists", Bson.Bool (Random.bool ())) ]
  | 11 -> d [ ("$type", s (pick [ "number"; "string"; "date"; "array"; "object"; "null" ])) ]
  | 12 -> d [ ("$not", d [ ("$lt", value ()) ]) ]
  | 13 -> d [ ("$elemMatch", if Random.bool () then d [ ("$gt", value ()) ] else d [ (pick [ "p"; "q"; "t" ], value ()) ]) ]
  | 14 -> d [ ("$regex", s (pick [ "^p"; "a"; "e"; "^o" ])) ]
  | _ -> if Random.int 4 = 0 then d [ ("$mod", Bson.array [ Int 2; Int 0 ]) ] else d [ ("$size", Bson.Int (Random.int 3)) ]

let rec selector vars depth =
  let clause () =
    let of_document (name, kind) = if String.starts_with ~prefix:"CURRENT." name then Some (String.sub name 8 (String.length name - 8), kind) else None in
    let made = List.filter_map of_document vars in
    let name, kind = pick (if made <> [] && Random.int 3 > 0 then made else asked) in
    (name, condition (if Random.int 9 = 0 then pick kinds else kind))
  in
  let some most = Bson.array (List.init (1 + Random.int most) (fun _ -> selector vars (depth - 1))) in
  match Random.int (if depth = 0 then 6 else 10) with
  | 6 -> alone "$or" (some 3)
  | 7 -> alone (pick [ "$and"; "$nor" ]) (some 2)
  | 8 -> alone "$expr" (one_of Truth vars)
  | 9 -> d [ clause (); ("$expr", one_of Truth vars) ]
  | _ -> d (List.init (if Random.int 4 = 0 then 2 else 1) (fun _ -> clause ()))

let inside at = [ (at ^ ".p", Number); (at ^ ".q", Number); (at ^ ".t", Text); (at ^ ".on", Date) ]

(* What is taken apart, and what is there then: mostly a list, but also something else, and also behind one or in one that was taken apart before. *)
let unwound =
  [ ("items", inside "items"); ("items", inside "items"); ("items", inside "items"); ("l", [ ("l", Number) ]); ("g", [ ("g", Text) ]);
    ("deep", inside "deep.items"); ("deep.items", inside "deep.items"); ("o", inside "o"); ("o.q", []); ("r.t", []); ("x", inside "x"); ("n", []); ("nobody", []) ]

(* A stage, with what the later ones can name behind it. *)
let stage vars =
  let computed n =
    let made = some_of made n in
    let value (name, kind) = (name, one_of (if Random.int 9 = 0 then pick kinds else kind) vars) in
    (List.map value made, List.map (fun (name, kind) -> ("CURRENT." ^ name, kind)) made @ vars)
  in
  match Random.int 18 with
  | 14 | 15 | 16 | 17 ->
    let at, inside = pick unwound in
    let path = [ ("path", s ("$" ^ at)) ] and one_in n more = if Random.int n = 0 then more else [] in
    let more = one_in 4 [ ("preserveNullAndEmptyArrays", Bson.Bool true) ] @ one_in 6 [ ("includeArrayIndex", s (pick [ "x"; "y"; "n"; "x.y"; at; "o" ])) ] in
    (alone "$unwind" (if more = [] && Random.bool () then s ("$" ^ at) else d (path @ more)), List.map (fun (name, kind) -> ("CURRENT." ^ name, kind)) inside @ vars)
  | 0 | 1 | 2 | 3 -> let fields, vars = computed 3 in (d [ (pick [ "$set"; "$addFields" ], d fields) ], vars)
  | 4 | 5 ->
    let fields, vars = computed 3 in
    let id = match Random.int 4 with 0 -> [ ("_id", Bson.Int 0) ] | 1 -> [ ("_id", s "$n") ] | _ -> [] in
    (d [ ("$project", d (id @ (if Random.int 3 = 0 then [] else List.map (fun name -> (name, Bson.Int 1)) (some_of kept 5)) @ fields)) ], vars)
  | 6 -> (d [ ("$project", d (List.map (fun name -> (name, Bson.Int 0)) (some_of kept 3))) ], vars)
  | 7 -> (d [ ("$unset", Bson.array (List.map s (some_of kept 3))) ], vars)
  | 8 ->
    let root =
      match Random.int 6 with
      | 0 -> s "$o"
      | 1 -> s "$$ROOT"
      | 2 -> d (fst (computed 4))
      | 3 -> call "$ifNull" [ s "$o"; d [ ("p", Int 1) ] ]
      | _ -> one_of Object vars
    in
    let stage = if Random.bool () then alone "$replaceWith" root else alone "$replaceRoot" (d [ ("newRoot", root) ]) in
    (stage, [ ("CURRENT.p", Number); ("CURRENT.q", Number); ("CURRENT.t", Text) ])
  | _ -> (alone "$match" (if Random.int 4 = 0 then alone "$expr" (one_of Truth vars) else selector vars 2), vars)

(* a group or a number, and what is done with a document before *)
let stages () =
  let last vars = match Random.int 12 with 0 | 1 -> alone "$count" (Bson.str "n") | 2 | 3 -> bucket vars | _ -> group ~vars () in
  let rec go vars n = if n = 0 then [ last vars ] else let stage, vars = stage vars in stage :: go vars (n - 1) in
  go [] (1 + Random.int 3)
