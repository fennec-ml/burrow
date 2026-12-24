open Refused

let name = "$score"
let kinds = [ "none"; "sigmoid"; "minMaxScaler" ]
let options = Declared.(make ~needed:[ "score" ] [ ("score", Any); ("normalization", One_of kinds); ("weight", Number); ("scoreDetails", Flag) ])

let number v =
  match Bson.as_float v with
  | Some f -> f
  | None -> refuse 14 "Meta field 'score' requires numeric type, found %s" (if v == Fold.missing then "missing" else Schema.type_name v)

let sigmoid x = 1. /. (1. +. exp (-.x))

let scaled values =
  let end_ is_further = List.fold_left (fun a b -> if is_further (Float.compare b a) then b else a) in
  match values with
  | [] -> Fun.id
  | first :: others ->
    let least = end_ (fun c -> c < 0) first others and greatest = end_ (fun c -> c > 0) first others in
    if Float.compare least greatest = 0 then Fun.const 0. else fun v -> (v -. least) /. (greatest -. least)

let written e = "{ string: " ^ String.map (function '"' -> '\'' | c -> c) (Message.brief ~most:max_int e) ^ " }"

type t = { of_doc : Expr.t; kind : string; weight : float; told : (string * Bson.t) list option  (** what is told of it besides the numbers *) }

let read ?vars ?late spec =
  (match spec with Bson.Document _ -> () | _ -> refuse 9 "The %s stage specification must be an object, found %s" name (Schema.type_name spec));
  Declared.check_all options name spec;
  let kind = Option.value ~default:"none" (Declared.text spec "normalization") in
  let weight =
    match Bson.get spec "weight" with
    | None | Some Null -> 1.
    | Some v -> (
      let wrong sign least = refuse 2 "BSON field 'weight' value must be %s %d, actual value '%s'" sign least (Message.value v) in
      match number v with w when w > 1. -> wrong "<=" 1 | w when w < 0. -> wrong ">=" 0 | w -> if Float.is_nan w then 0. else w)
  in
  let e = Option.get (Bson.get spec "score") in
  let of_doc = Expr.compile ?vars ?late e in
  let told () = [ ("normalization", Bson.String kind); ("weight", Float weight); ("expression", String (written e)); ("details", Array []) ] in
  { of_doc; kind; weight; told = (if Declared.flag spec "scoreDetails" then Some (told ()) else None) }

let about = "the score calculated from multiplying a weight in the range [0,1] with either a normalized or nonnormalized value:"

let put t doc raw score =
  let score = Bson.Float (score *. t.weight) in
  let details told = ("scoreDetails", Bson.Document (("value", score) :: ("description", String about) :: ("rawScore", Float raw) :: told)) in
  Scored.set (("score", score) :: Option.to_list (Option.map details t.told)) doc

let is_of_each t = t.kind <> "minMaxScaler"
let raw t doc = number (Expr.run t.of_doc doc)
let each t doc = let raw = raw t doc in put t doc raw (if t.kind = "sigmoid" then sigmoid raw else raw)

let flow t : Flow.stage =
  if is_of_each t then Flow.map (each t)
  else
    Flow.gather (fun () ->
        let found = ref [] in
        let result () =
          let found = List.rev !found in
          let scaled = scaled (List.map snd found) in
          Seq.map (fun (doc, raw) -> put t doc raw (scaled raw)) (List.to_seq found)
        in
        { add = (fun doc -> found := (doc, raw t doc) :: !found); result })
