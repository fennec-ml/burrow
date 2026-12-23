open Query

let is_letter c = (c >= 'a' && c <= 'z') || c >= '\128'
let is_part c = is_letter c || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c = '_'

let check name =
  let invalid format = Printf.ksprintf (fun why -> Refused.refuse 9 "Invalid 'let' parameter :: caused by :: '%s' %s" name why) format in
  if name = "" then Refused.refuse 9 "empty variable names are not allowed";
  if name = "NOW" || name = "CLUSTER_TIME" || name = "USER_ROLES" then Refused.refuse 4738901 "Attempt to set internal constant: %s" name;
  if name <> "CURRENT" then begin
    if not (is_letter name.[0]) then invalid "starts with an invalid character for a user variable name";
    String.iter (fun c -> if not (is_part c) then invalid "contains an invalid character for a variable name: '%c'" c) name
  end

(* they are worked out before there is any document *)
let rec reads_document : Bson.t -> bool = function
  | String s when String.starts_with ~prefix:"$$" s -> List.mem (List.hd (String.split_on_char '.' s)) [ "$$ROOT"; "$$CURRENT" ]
  | String s -> String.length s > 1 && s.[0] = '$'
  | Document [ ("$literal", _) ] -> false
  | Document fields -> List.exists (fun (_, v) -> reads_document v) fields
  | Array l -> List.exists reads_document l
  | _ -> false

let of_let (vars : Vars.t) (t : Bson.t) =
  let add (vars : Vars.t) (name, v) =
    check name;
    if reads_document v then
      Refused.refuse 4890500
        "Command let Expression tried to access a field, but this is not allowed because command let expressions run before the query examines any documents.";
    { vars with named = vars.named @ [ (name, ref (Expr.run (Expr.compile ~vars v) (Document []))) ]; fixed = true }
  in
  List.fold_left add vars (Bson.fields t)
