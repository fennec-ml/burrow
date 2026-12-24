open Query
module Table = Fold.Table

type join = { from : string; local : string; foreign : string; into : string; how : Joined.how; stages : Aggregate.t list }
type step = Join of join | Match of Matcher.t | Show of Projection.t

let by_name options = List.sort (fun (a, _) (b, _) -> String.compare a b) options

(* What an [$unwind] of the field makes of it. *)
let unwound into (stage : Bson.t) : Joined.how option =
  match stage with
  | Document [ ("$unwind", how) ] -> (
    let options = match how with String _ -> [ ("path", how) ] | _ -> by_name (Bson.fields how) in
    match options with
    | ("path", String path) :: _ when path <> "$" ^ into -> None
    | [ _ ] | [ _; ("preserveNullAndEmptyArrays", Bool false) ] -> Some Each
    | [ _; ("preserveNullAndEmptyArrays", Bool true) ] -> Some Each_or_none
    | _ -> None)
  | _ -> None

let join options (stages : (Bson.t * Aggregate.t) list) =
  match ((if List.compare_length_with options 4 = 0 then by_name options else []), stages) with
  | [ ("as", Bson.String into); ("foreignField", Bson.String foreign); ("from", Bson.String from); ("localField", Bson.String local) ], (_, it) :: behind
    when not (String.contains into '.') -> (
    let join = { from; local; foreign; into; how = All; stages = [ it ] } in
    match behind with
    | (stage, unwinding) :: rest -> (
      match unwound into stage with Some how -> Some ({ join with how; stages = [ it; unwinding ] }, rest) | None -> Some (join, behind))
    | [] -> Some (join, []))
  | _ -> None

let rec steps = function
  | [] -> Some []
  | (Bson.Document [ ("$lookup", Bson.Document options) ], _) :: _ as stages ->
    Option.bind (join options stages) (fun (join, rest) -> Option.map (List.cons (Join join)) (steps rest))
  | (_, stage) :: rest ->
    let step = match Aggregate.condition stage with Some asks -> Some (Match asks) | None -> Option.map (fun shown -> Show shown) (Aggregate.copied stage) in
    Option.bind step (fun step -> Option.map (List.cons step) (steps rest))

let of_stages stages = Option.bind (Aggregate.apart stages) steps

(* So much is made at once. *)
let at_once = ref (1 lsl 20)

(* And no document can have more in it than this. With the names of the elements it is still less than its size can say, and than an int of 31 bits. *)
let too_large = 1 lsl 29

let rec split n l into = match l with x :: rest when n > 0 -> split (n - 1) rest (x :: into) | _ -> (List.rev into, l)

(* The next of these rows, of which the last can be a part of one, and the rest. *)
let next how rows =
  let size (raw : Raw.t) = raw.size in
  let rec some left taken = function
    | Joined.Found (outer, (_ :: _ as found)) :: rest when how <> Joined.All ->
      let rec take left its = function
        | raw :: more when left > 0 || its = [] -> take (left - size outer - size raw) (raw :: its) more
        | more -> (left, Joined.Found (outer, List.rev its), if more = [] then rest else Found (outer, more) :: rest)
      in
      let left, row, rest = take left [] found in
      on left (row :: taken) rest
    | (Found (outer, found) as row) :: rest ->
      let add all raw = let all = all + size raw in if all > too_large then Limits.check_made all; all in
      on (left - List.fold_left add (size outer) found) (row :: taken) rest
    | (Made texts as row) :: rest -> on (List.fold_left (fun left text -> left - String.length text) left texts) (row :: taken) rest
    | [] -> (List.rev taken, [])
  and on left taken rest = if left <= 0 then (List.rev taken, rest) else some left taken rest in
  some !at_once [] rows

(* Who asks alone is often one without the field, and the next one as well: what was found for them is not looked for again. So many bytes are kept, and it
   can be the values that are large. *)
let most_known = 1 lsl 22

let remembering ask =
  let known = Table.create 16 and room = ref most_known in
  fun keys ->
    let asked = Bson.Document [ ("", Array keys) ] in
    match Table.find_opt known asked with
    | Some found -> found
    | None ->
      let found = ask keys in
      let size = match Codec.length asked with n -> n | exception Refused.Refused _ -> most_known in
      room := !room - size - (72 * (1 + List.length found));
      if !room < 0 then (Table.reset known; room := most_known) else Table.add known asked found;
      found

let through join found ~alone ~joined ~run =
  let path = Path.parse join.local and decode = Raw.decode ~only:[ join.local ] and alone = remembering alone in
  let keys raw = Aggregate.looked_for path (decode raw) in
  let by_stages raw = Joined.Made (List.map Codec.encode (List.fold_left (fun docs stage -> run stage docs) [ Raw.decode raw ] join.stages)) in
  let rec made rows =
    match Joined.put joined join.into join.how rows with
    | Rows raws -> raws
    | Odd at -> made (List.mapi (fun n row -> match row with Joined.Found (raw, _) when n = at -> by_stages raw | row -> row) rows)
  in
  let rec give rows () =
    if rows = [] then Seq.Nil
    else let now, later = next join.how rows in Seq.Cons (made now, give later)
  in
  let rec of_batch raws () =
    if raws = [] then Seq.Nil
    else begin
      let now, later = split (By_value.at_once found) raws [] in
      let asking = List.map keys now in
      let its keys = function Some its -> its | None -> alone keys in
      let rows = List.map2 (fun raw its -> Joined.Found (raw, its)) now (List.map2 its asking (By_value.find_raws found asking)) in
      Seq.append (give rows) (of_batch later) ()
    end
  in
  Seq.concat_map of_batch

let shown ~joined encode =
  let show raws = match Joined.put joined "" All [ Made (List.map encode raws) ] with Rows raws -> raws | Odd _ -> assert false in
  Seq.map show
