open Burrow
open Query

type result = { n : int; modified : int; upserted : Bson.t option }

(* [count] statements from [first] on, each with this result *)
type run = { first : int; count : int; result : result }
type what = Statements of run list | Answer of Bson.t | Transaction

(* ---- statements ---------------------------------------------------------------------------------------- *)

let find runs i = List.find_map (fun r -> if i >= r.first && i < r.first + r.count then Some r.result else None) runs

let add runs i result =
  match runs with
  | r :: rest when r.first + r.count = i && result.upserted = None && r.result = result -> { r with count = r.count + 1 } :: rest
  | runs -> { first = i; count = 1; result } :: runs

(* ---- on disk --------------------------------------------------------------------------------------------- *)

let key session = "session:" ^ session

let of_run r =
  let upserted = match r.result.upserted with Some id -> [ id ] | None -> [] in
  Bson.Array ([ Bson.Int r.first; Int r.count; Int r.result.n; Int r.result.modified ] @ upserted)

let run_of = function
  | Bson.Array (Int first :: Int count :: Int n :: Int modified :: upserted) ->
    { first; count; result = { n; modified; upserted = (match upserted with id :: _ -> Some id | [] -> None) } }
  | _ -> Refused.refuse 217 "what this session has written is not known any more"

let encoded number what =
  let what =
    match what with
    | Statements runs -> ("statements", Bson.Array (List.map of_run runs))
    | Answer a -> ("answer", a)
    | Transaction -> ("transaction", Bool true)
  in
  Codec.encode (Bson.doc [ ("at", Answer.now ()); ("number", Int64 number); what ])

let what_of doc =
  match (Bson.get doc "statements", Bson.get doc "answer") with
  | Some (Array runs), _ -> Statements (List.map run_of runs)
  | _, Some a -> Answer a
  | _ -> Transaction

let remember engine tx ~session number what = Engine.note engine ~tx (key session) (Some (encoded number what))

let look engine ?tx ~session () =
  Option.map
    (fun data -> let doc = Codec.decode data in (Option.value ~default:(-1L) (Fields.long doc "number"), what_of doc))
    (Engine.noted engine ?tx (key session))

let forget_old engine =
  let limit = Int64.of_float ((Unix.gettimeofday () -. Session.lifetime) *. 1000.) in
  let old data = match Bson.get (Codec.decode_fields [ "at" ] data) "at" with Some (Date at) -> at < limit | _ -> true in
  let all = Engine.notes engine (fun key data -> if String.starts_with ~prefix:"session:" key && old data then Some key else None) in
  let forget tx key = if Option.fold ~none:false ~some:old (Engine.noted engine ~tx key) then Engine.note engine ~tx key None in
  if all <> [] then Engine.together engine (fun tx -> List.iter (forget tx) all)
