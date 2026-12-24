open Query

type condition = { holds : Bson.t -> bool; reads : string list option }
type t = { stages : Aggregate.t; asked : Bson.t list; selector : Matcher.t; conditions : condition list; split : bool }

(* ---- which there can be --------------------------------------------------------------------------------- *)

let splitting = "$changeStreamSplitLargeEvent"
let sources = [ "$collStats"; "$documents"; "$indexStats"; "$planCacheStats"; "$querySettings" ]
let one_by_one = [ "$match"; "$project"; "$addFields"; "$set"; "$unset"; "$replaceRoot"; "$replaceWith"; "$redact"; "$fill"; "$score" ]

(* These are short for others, and MongoDB names the first of those that may not be there. *)
let made_of =
  [ ("$count", "$group"); ("$sortByCount", "$group"); ("$bucket", "$group"); ("$setWindowFields", "$sort"); ("$densify", "$sort"); ("$unset", "$project");
    ("$replaceWith", "$replaceRoot"); ("$score", "$setMetadata") ]

let name_of = function Bson.Document [ (name, _) ] -> name | _ -> Refused.refuse 40323 "A pipeline stage specification object must contain exactly one field."

let rec first_of stage =
  match (name_of stage, stage) with
  | "$fill", Bson.Document [ (_, spec) ] -> if Bson.get spec "sortBy" = None then "$addFields" else "$sort"
  | (("$rankFusion" | "$scoreFusion") as name), Document [ (_, spec) ] -> ( match Scored.first_pipeline spec with stage :: _ -> first_of stage | [] -> name)
  | name, _ -> Option.value ~default:name (List.assoc_opt name made_of)

let check_splitting stage =
  match stage with
  | Bson.Document [ (_, Document []) ] -> ()
  | _ -> Refused.refuse 7182800 "%s spec should be an empty object" splitting

let check_place ?(spec = Bson.Null) name =
  let name = if name = "$score" && Bson.get_string spec "normalization" = Some "minMaxScaler" then "$_internalSetWindowFields" else name in
  if not (List.mem name one_by_one) then
    Refused.refuse 20 "%s is not permitted in a $changeStream pipeline" (Option.value ~default:name (List.assoc_opt name made_of))

(* all of which have to hold *)
let conditions_of selector =
  let condition node =
    let alone = Matcher.of_nodes selector [ node ] in
    { holds = Matcher.matches alone; reads = Matcher.fields alone }
  in
  List.map condition (match Matcher.simplified selector with And nodes -> nodes | node -> [ node ])

let compile ?vars stages =
  let is_splitting stage = name_of stage = splitting in
  let parts, others = List.partition is_splitting stages in
  List.iter check_splitting parts;
  let check_source = function
    | "$changeStream" -> Refused.refuse 40602 "$changeStream is only valid as the first stage in a pipeline"
    | name -> if List.mem name sources then check_place name
  in
  List.iter (fun stage -> check_source (name_of stage)) others;
  let by_text = function Bson.Document [ ("$match", selector) ] -> Text_index.is_asked_in selector | _ -> false in
  if List.exists by_text others then Text_index.not_first ();
  (* what is wrong within a stage is said before that it cannot be here *)
  let compiled = Aggregate.compile ?vars ~behind:true others in
  List.iter (fun stage -> let name = name_of stage in check_place ?spec:(Bson.get stage name) name) others;
  (match List.rev stages with
   | last :: before when List.exists is_splitting before || (parts <> [] && not (is_splitting last)) ->
     Refused.refuse 7182802 "%s must be the last stage in the pipeline" splitting
   | _ -> ());
  let first, _ = Aggregate.split compiled in
  let selector = Matcher.compile ?vars first.selector in
  { stages = compiled; asked = others; selector; conditions = conditions_of selector; split = parts <> [] }

let selector t = t.selector
let split t = t.split
let of_each_event t = t.asked

(* ---- what they do ------------------------------------------------------------------------------------------- *)

let can_pass t ?(unknown = []) event =
  let is_unknown { reads; _ } = match reads with Some names -> List.exists (fun name -> List.mem name unknown) names | None -> unknown <> [] in
  List.for_all (fun condition -> is_unknown condition || condition.holds event) t.conditions

let check_token ~token event =
  let shown v = Message.value (Bson.doc (match v with Some id -> [ ("_id", id) ] | None -> [])) in
  match Bson.get event "_id" with
  | Some id when Bson.equal id token -> ()
  | other ->
    Refused.refuse 280
      "Encountered an event whose _id field, which contains the resume token, was modified by the pipeline. Modifying the _id field of an event makes it impossible to resume the stream from that point. Only transformations that retain the unmodified _id field are allowed. Expected: %s but found: %s"
      (shown (Some token)) (shown other)

let decoded fields = Codec.decode (Codec.assemble fields)

let run t ~token ({ fields; lacks; _ } : Change_event.t) =
  match lacks with
  | Some { unknown; why } -> if can_pass t ~unknown (decoded fields) then Refused.refuse 47 "%s" (Lazy.force why) else None
  | None when t.asked = [] -> Some fields
  | None -> (
    let event = decoded fields in
    match Aggregate.run t.stages (Seq.return event) with
    | [] -> None
    (* one that was only looked at is still in its parts, most of which are encoded *)
    | made :: _ when made == event -> Some fields
    | made :: _ -> check_token ~token made; Some (Answer.values (Bson.fields made)))
