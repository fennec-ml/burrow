open Burrow
open Query

(* [$merge] needs a unique index *)
let check_merged ask c =
  match Engine.kind c with
  | Series _ -> Refused.refuse 1074330 "Cannot find index to verify that join fields will be unique: Timeseries collections cannot have unique indexes"
  | Ordinary | View _ | Capped _ | Clustered _ -> Ask.no_view ask c

let check_replaced ask c =
  match Engine.kind c with
  | Capped _ -> Refused.refuse 17152 "namespace '%s' is capped so it can't be used for $out" (Ask.namespace ask (Engine.name c))
  | Ordinary | View _ | Clustered _ | Series _ -> ()

(* The collection of [$out] with [timeseries] is made as one, or is such a one already. *)
let need_series (ask : Ask.t) tx name how =
  let e = Ask.engine ask and wanted = Creating.series ask name (Document []) how in
  match (Option.map Engine.kind (Engine.collection_opt e ~tx name), wanted) with
  | None, _ -> Engine.create_collection e ~tx (Engine.collection e name) ~kind:wanted ()
  | Some (Series was), Series s when s.time = was.time && s.meta = was.meta && s.span = was.span -> ()
  | Some (Series _ as was), _ ->
    Refused.refuse 7406103 "Time-series options inputted must match the existing time-series collection. Received: %s Found: %s" (Shown.value how)
      (Shown.value (Document (Kind.options was)))
  | Some _, _ -> Refused.refuse 7268700 "Cannot create a time-series collection from a non time-series collection or view."

(* Of a document that is not like the others: whether it had to be new, or was to change one that is there. *)
let not_merged spec (e : Answer.error) =
  let only_new = Bson.get spec "whenMatched" = Some (Bson.String "fail") in
  let how = if only_new then "" else "Plan executor error during update :: caused by :: " in
  let because what = { e with why = Printf.sprintf "$merge %s :: caused by :: %s%s" what how e.why } in
  let on = match Bson.get spec "on" with Some (Array names) -> names | Some name -> [ name ] | None -> [ String "_id" ] in
  let clash = Option.fold ~none:[] ~some:(fun keys -> List.map (fun (name, _) -> Bson.str name) (Bson.fields keys)) (List.assoc_opt "keyPattern" e.more) in
  match e.code with
  | 11000 when only_new && List.sort compare clash = List.sort compare on ->
    because "with whenMatched: fail found an existing document with the same values for the 'on' fields"
  | 11000 -> because "failed due to a DuplicateKey error"
  | 66 -> because "failed to update the matching document, did you attempt to modify the _id or the shard key?"
  | _ -> e

let by (there : Ask.t) ~ns (name, spec) (output : Output.t) f =
  let is_there = Option.map snd (Ask.existing there output.into) in
  let write before = Writing.as_one there (Writing.into there output.into) (fun tx -> before tx; ignore (f (Ask.engine there) tx)) in
  let during f = Batches.during (Batches.command "aggregate" ns) f in
  if name = "$merge" then begin
    Option.iter (check_merged there) is_there;
    during (fun () -> try write ignore with Answer.Failed e -> raise (Answer.Failed (not_merged spec e)))
  end
  else
    during (fun () ->
        Option.iter (check_replaced there) is_there;
        write (fun tx -> Option.iter (need_series there tx output.into) (Fields.object_opt spec "timeseries")))
