open Refused

type matched = Replace | Keep | Merge | Fail | Pipeline of (string * Expr.t * Bson.t ref) list * (Bson.t -> Bson.t)
type how = Out | Into of { on : string list; matched : matched; unmatched : [ `Insert | `Discard | `Fail ] }
type t = { db : string option; into : string; how : how }

let options name known (spec : Bson.t) =
  List.iter (fun (k, _) -> if not (List.mem k known) then refuse 40415 "BSON field '%s.%s' is an unknown field." name k) (Bson.fields spec);
  Bson.get spec

let place name (v : Bson.t) =
  match v with
  | String into when into <> "" -> (None, into)
  | Document _ -> (
    match options name [ "db"; "coll" ] v with
    | part -> ( match (part "db", part "coll") with Some (String db), Some (String into) -> (Some db, into) | _ -> refuse 16990 "%s needs 'db' and 'coll'" name))
  | _ -> refuse 16990 "%s only supports a string or object argument, but found %s" name (Schema.type_name v)

let merge (spec : Bson.t) =
  let name = "$merge" in
  let part = match spec with Document _ -> options name [ "into"; "on"; "let"; "whenMatched"; "whenNotMatched" ] spec | v -> fun k -> if k = "into" then Some v else None in
  let db, into = place name (match part "into" with Some v -> v | None -> refuse 40414 "BSON field '$merge.into' is missing but a required field") in
  let on =
    match part "on" with
    | None -> [ "_id" ]
    | Some (String s) -> [ s ]
    | Some (Array (_ :: _ as l)) -> List.map (function Bson.String s -> s | _ -> refuse 51134 "$merge 'on' array elements must be strings") l
    | Some (Array []) -> refuse 51187 "If explicitly specifying $merge 'on', must include at least one field"
    | Some v -> refuse 51186 "$merge 'on' field  must be either a string or an array of strings, but found %s" (Schema.type_name v)
  in
  let matched =
    match part "whenMatched" with
    | None -> Merge
    | Some (String "replace") -> Replace
    | Some (String "keepExisting") -> Keep
    | Some (String "merge") -> Merge
    | Some (String "fail") -> Fail
    | Some (Array stages) ->
      let incoming = [ ("new", Bson.String "$$ROOT") ] in
      let given = match part "let" with Some v -> List.filter (fun (k, _) -> k <> "new") (Bson.fields v) @ incoming | None -> incoming in
      let lets = List.map (fun (name, e) -> (name, Expr.compile e, ref Bson.Null)) given in
      Pipeline (lets, Aggregate.update ~vars:(List.map (fun (name, _, cell) -> (name, cell)) lets) stages)
    | Some v -> refuse (match v with String _ -> 2 | _ -> 14) "%s is not a value for $merge.whenMatched" (Bson.to_string v)
  in
  (match (matched, part "let") with Pipeline _, _ | _, None -> () | _ -> refuse 51199 "Cannot use 'let' variables with 'whenMatched' mode that is not a pipeline");
  let unmatched =
    match part "whenNotMatched" with
    | None | Some (String "insert") -> `Insert
    | Some (String "discard") -> `Discard
    | Some (String "fail") -> `Fail
    | Some v -> refuse 2 "Enumeration value '%s' for field '$merge.whenNotMatched' is not a valid value." (Bson.to_string v)
  in
  { db; into; how = Into { on; matched; unmatched } }

let rec split = function
  | [] -> ([], None)
  | [ Bson.Document [ ("$out", v) ] ] -> let db, into = place "$out" v in ([], Some { db; into; how = Out })
  | [ Document [ ("$merge", v) ] ] -> ([], Some (merge v))
  | stage :: rest -> let rest, output = split rest in (stage :: rest, output)

type target = {
  find : Bson.t -> Bson.t option;
  insert : Bson.t -> unit;
  replace : Bson.t -> Bson.t -> unit;
  clear : unit -> unit;
  unique : string list -> bool;
}

let write t target docs =
  match t.how with
  | Out -> target.clear (); List.iter target.insert docs
  | Into { on; matched; unmatched } ->
    if on <> [ "_id" ] && not (target.unique on) then refuse 51183 "Cannot find index to verify that join fields will be unique";
    let one doc =
      let value name =
        match Bson.get doc name with
        | Some Null | None -> refuse 51132 "$merge write error: 'on' field '%s' cannot be missing, null or undefined" name
        | Some (Array _) -> refuse 51185 "$merge write error: 'on' field '%s' cannot be an array" name
        | Some v -> (name, Bson.Document [ ("$eq", v) ])
      in
      if on = [ "_id" ] && Bson.get doc "_id" = None then target.insert doc
      else begin
        let selector = Bson.Document (List.map value on) in
        let put old now =
          let id d = Bson.get d "_id" in
          match (id old, id now) with
          | Some a, Some b when not (Bson.same a b) ->
            refuse 66 "$merge failed to update the matching document, did you attempt to modify the _id or the shard key?"
          | Some a, None -> target.replace selector (Document (("_id", a) :: Bson.fields now))
          | _ -> if not (Bson.same old now) then target.replace selector now
        in
        match (target.find selector, matched) with
        | None, _ -> (
          match unmatched with
          | `Insert -> target.insert doc
          | `Discard -> ()
          | `Fail -> refuse 13113 "$merge could not find a matching document in the target collection for at least one document in the source collection")
        | Some _, Keep -> ()
        | Some _, Fail -> refuse 11000 "$merge found a matching document, which whenMatched: fail does not allow"
        | Some old, Replace -> put old doc
        | Some old, Merge ->
          let both = Fold.merge () in
          List.iter both.add [ old; doc ];
          put old (both.result ())
        | Some old, Pipeline (lets, change) ->
          List.iter (fun (_, e, cell) -> cell := Expr.run e doc) lets;
          put old (change old)
      end
    in
    List.iter one docs
