type sign = Equal | Different | Less | At_most | More | At_least | Among
type 'a t = Compares of string * sign * 'a | All of 'a t list | Any of 'a t list | Other of Bson.t

let operators = [ (Equal, "$eq"); (Different, "$ne"); (Less, "$lt"); (At_most, "$lte"); (More, "$gt"); (At_least, "$gte"); (Among, "$in") ]

(* the same with its two sides exchanged *)
let turned = function Less -> Some More | At_most -> Some At_least | More -> Some Less | At_least -> Some At_most | Among -> None | sign -> Some sign

let path : Bson.t -> string option = function
  | String s when String.length s > 1 && s.[0] = '$' && s.[1] <> '$' -> Some (String.sub s 1 (String.length s - 1))
  | _ -> None

let rec read fixed (e : Bson.t) =
  let compares field sign other = match path field with Some path -> Option.map (fun v -> Compares (path, sign, v)) (fixed other) | None -> None in
  let either_way (sign, _) a b = match compares a sign b with None -> Option.bind (turned sign) (fun sign -> compares b sign a) | found -> found in
  match e with
  | Document [ ("$and", Array l) ] -> All (List.map (read fixed) l)
  | Document [ ("$or", Array l) ] -> Any (List.map (read fixed) l)
  | Document [ (name, Array [ a; b ]) ] ->
    let found = Option.bind (List.find_opt (fun (_, operator) -> String.equal operator name) operators) (fun operator -> either_way operator a b) in
    Option.value ~default:(Other e) found
  | _ -> Other e

let expression path sign v : Bson.t =
  let v = if v == Fold.missing then Bson.String "$$REMOVE" else Document [ ("$literal", v) ] in
  Document [ (List.assoc sign operators, Array [ String ("$" ^ path); v ]) ]
