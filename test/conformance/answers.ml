(* The questions of cases.json, what a real mongod said to each, and what Burrow says in memory. *)

open Burrow_core
module B = Bson

let read file = Ejson.of_string (In_channel.with_open_bin (Filename.concat (if Sys.file_exists file then "" else "../conformance") file) In_channel.input_all)
let cases = read "cases.json"
let answers = read "answers.json"
let list doc key = Option.value ~default:[] (B.get_list doc key)
let field doc key = Option.value ~default:(B.doc []) (B.get doc key)

(* the shell that recorded the answers writes the double 5.0 as the int 5, and the last digit of a sine is anyone's *)
let rec plain : B.t -> B.t = function
  | Float f when Float.is_integer f && Float.abs f < 2147483648. -> Int (int_of_float f)
  | Float f when Float.is_finite f -> Float (float_of_string (Printf.sprintf "%.14g" f))
  | Document d -> Document (List.map (fun (k, v) -> (k, plain v)) d)
  | Array l -> Array (List.map plain l)
  | v -> v

let show v = Ejson.to_string (plain v)
let refused f = match f () with v -> show v | exception Refused.Refused _ -> "refused"
let expected v = match v with B.Document [ ("error", _) ] -> "refused" | v -> show v

type row = { asked : string; mongod : string; burrow : string }

(* a browser and a small Linux do not know time zones by name *)
let zones = lazy (match Query.Calendar.zone "Europe/Berlin" 0L with (_ : int64) -> true | exception Refused.Refused _ -> false)
let zoned r = List.mem "Europe" (String.split_on_char '"' (String.map (function '/' -> '"' | c -> c) r.asked))

(* every difference in one report, or nothing *)
let differences rows =
  match List.filter (fun r -> r.mongod <> r.burrow && (Lazy.force zones || not (zoned r))) rows with
  | [] -> None
  | wrong ->
    let line r = Printf.sprintf "\n    %s\n      mongod %s\n      burrow %s" r.asked r.mongod r.burrow in
    Some (Printf.sprintf "%d of %d differ%s" (List.length wrong) (List.length rows) (String.concat "" (List.map line wrong)))

let ids docs = B.array (List.map (fun d -> field d "_id") docs)
let values = list cases "values"
let value_docs = List.mapi (fun i v -> B.doc [ ("_id", B.int i); ("a", v) ]) values @ [ B.doc [ ("_id", B.int (List.length values)) ] ]

let filled docs =
  let c = Minimongo.create () in
  List.iter (fun d -> ignore (Minimongo.insert c d)) docs;
  c

let by_id = B.doc [ ("_id", B.int 1) ]

(* an index must not change an answer *)
let both_ways docs fields ask =
  let bare = filled docs and indexed = filled docs in
  List.iter (fun f -> Minimongo.ensure_index indexed ~name:f ~keys:(Bson.doc [ (f, Bson.int 1) ]) ~unique:false ~sparse:(f = "sparse")) fields;
  fun q ->
    let answer = refused (fun () -> ask bare q) in
    let again = refused (fun () -> ask indexed q) in
    if answer = again then answer else Printf.sprintf "%s, but %s with an index" answer again

let condition op v =
  match op with
  | "literal" -> v
  | "$in" | "$nin" -> B.doc [ (op, B.array [ v ]) ]
  | "$not$eq" -> B.doc [ ("$not", B.doc [ ("$eq", v) ]) ]
  | "$not$gt" -> B.doc [ ("$not", B.doc [ ("$gt", v) ]) ]
  | _ -> B.doc [ (op, v) ]

let matrix op =
  let ask = both_ways value_docs [ "a" ] (fun c selector -> ids (Minimongo.fetch (Minimongo.find c ~selector ~sort:by_id ()))) in
  List.map2
    (fun v answer -> { asked = show (condition op v); mongod = expected answer; burrow = ask (B.doc [ ("a", condition op v) ]) })
    values
    (list (field answers "matrix") op)

let operators = List.filter_map (function B.String op -> Some op | _ -> None) (list cases "operators")

let order () =
  let sorted dir = show (ids (Minimongo.fetch (Minimongo.find (filled value_docs) ~sort:(B.doc [ ("a", B.int dir); ("_id", B.int 1) ]) ()))) in
  [ { asked = "up"; mongod = show (field answers "order"); burrow = sorted 1 }; { asked = "down"; mongod = show (field answers "orderDown"); burrow = sorted (-1) } ]

let docs = list cases "docs"

let asked name ask =
  List.map2 (fun case answer -> { asked = show case; mongod = expected answer; burrow = ask case }) (list cases name) (list answers name)

let find () =
  asked "find"
    (both_ways docs [ "age"; "name"; "tags"; "addr.city"; "emails.address"; "n" ] (fun c case ->
         let selector = field case "q" and sort = Option.value ~default:by_id (B.get case "sort") in
         let found = Minimongo.fetch (Minimongo.find c ~selector ~sort ?skip:(B.get_int case "skip") ?limit:(B.get_int case "limit") ?fields:(B.get case "fields") ()) in
         if B.get case "fields" = None then ids found else B.array found))

let places () =
  let c = filled (list cases "places") in
  asked "geo" (fun selector ->
      refused (fun () ->
          let near = Query.(Matcher.nearest (Matcher.compile selector)) <> None in
          ids (Minimongo.fetch (Minimongo.find c ~selector ?sort:(if near then None else Some by_id) ()))))

let update () =
  asked "update" (fun case ->
      refused (fun () ->
          let c = filled (Option.fold ~none:[] ~some:(fun d -> [ B.doc (("_id", B.int 1) :: B.fields d) ]) (B.get case "d")) in
          ignore (Minimongo.update c ~upsert:(B.get_bool case "upsert" = Some true) ?filters:(B.get_list case "filters") (field case "q") (field case "u"));
          B.array (Minimongo.fetch (Minimongo.find c ()))))

let aggregate () =
  let c = filled docs and others = filled (list cases "others") in
  let others = function "others" -> others | _ -> Minimongo.create () in
  asked "aggregate" (fun stages -> refused (fun () -> B.array (Minimongo.aggregate ~others c (match stages with B.Array l -> l | _ -> assert false))))

let output () =
  let c = filled docs in
  asked "output" (fun stages ->
      let target = filled (list cases "target") in
      Minimongo.ensure_index target ~name:"k" ~keys:(B.doc [ ("k", B.int 1) ]) ~unique:true ~sparse:true;
      refused (fun () ->
          ignore (Minimongo.aggregate ~others:(fun _ -> target) c (match stages with B.Array l -> l | _ -> assert false));
          B.array (Minimongo.fetch (Minimongo.find target ~sort:by_id ()))))

let expressions () =
  asked "expr" (fun e ->
      refused (fun () ->
          let shape = B.doc [ ("_id", B.int 0); ("v", e); ("t", B.doc [ ("$type", e) ]) ] in
          Query.Projection.(apply (compile shape)) (field cases "exprDoc")))

let all =
  List.map (fun op -> (op ^ " between every pair of types", fun () -> matrix op)) operators
  @ [ ("the order of all values", order); ("find", find); ("places", places); ("update", update); ("aggregate", aggregate); ("$out and $merge", output);
      ("expressions", expressions) ]
