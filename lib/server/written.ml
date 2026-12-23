open Burrow
open Query

let refuse_capped ask c =
  match Engine.kind c with Capped _ -> Refused.refuse 17152 "namespace '%s' is capped so it can't be used for $out" (Ask.namespace ask (Engine.name c)) | _ -> ()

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

let by (there : Ask.t) ~ns stage (output : Output.t) f =
  let is_there = Option.map snd (Ask.existing there output.into) in
  let write ~explained =
    let write () = Writing.as_one there (Writing.into there output.into) (fun tx -> ignore (f (Ask.engine there) tx)) in
    try write () with Answer.Failed e -> raise (Answer.Failed (explained e))
  in
  match stage with
  | Bson.Document [ ("$merge", spec) ] ->
    Option.iter (Ask.no_view there) is_there;
    Batches.during (Batches.command "aggregate" ns) (fun () -> write ~explained:(not_merged spec))
  | _ -> Batches.during (Batches.command "aggregate" ns) (fun () -> Option.iter (refuse_capped there) is_there; write ~explained:Fun.id)
