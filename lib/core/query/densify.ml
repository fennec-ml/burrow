open Refused
open Options
module Table = Fold.Table

(* [Full] goes from the least value to the greatest of all the documents, [Partition] of each partition. *)
type bounds = Full | Partition | Between of Bson.t * Bson.t
type range = { step : Bson.t; unit : Calendar.unit_ option; bounds : bounds }

let is_date : Bson.t -> bool = function Date _ -> true | _ -> false

let same_kind (a : Bson.t) (b : Bson.t) =
  match (a, b) with Int _, Int _ | Int64 _, Int64 _ | Float _, Float _ | Decimal128 _, Decimal128 _ -> true | _ -> false

let range_of spec =
  let o = read "$densify.range" [ "step"; "unit"; "bounds" ] spec in
  let bounds = need any o "bounds" and step = need number o "step" and unit = Option.map Calendar.unit_ (string o "unit") in
  if Bson.compare step (Int 0) <= 0 then refuse 5733401 "The step parameter in a range statement must be a strictly positive numeric value";
  if unit <> None && Num.to_int64 step = None then refuse 6586400 "The step parameter in a range statement must be a whole number when densifying a date range";
  let bounds =
    match bounds with
    | String "full" -> Full
    | String "partition" -> Partition
    | String _ -> refuse 5946802 "Bounds string must either be 'full' or 'partition'"
    | Array [ low; high ] ->
      let dates = is_date low && is_date high in
      if not (dates || (Num.is_number low && Num.is_number high)) then refuse 5733406 "A bounding array must contain either both dates or both numeric types";
      if Bson.compare low high > 0 then refuse 5733402 "A bounding array must be an ascending array of either two dates or two numbers";
      if dates && unit = None then refuse 5733410 "A bounding array of dates must specify a unit";
      if (not dates) && unit <> None then refuse 5733409 "Numeric bounds may not have unit parameter";
      if not (dates || (same_kind low high && same_kind low step)) then refuse 5876900 "Upper bound, lower bound, and step must all have the same type";
      Between (low, high)
    | Array _ -> refuse 5733403 "A bounding array in a range statement must have exactly two elements"
    | _ -> refuse 5733404 "The bounds in a range statement must be the string 'full', 'partition', or an ascending array of two numbers or two dates"
  in
  { step; unit; bounds }

let after { step; unit; _ } (v : Bson.t) =
  match (v, unit) with
  | Date ms, Some unit -> Bson.Date (Calendar.add Calendar.utc unit (Option.get (Num.to_int64 step)) ms)
  | _ -> Num.plus v step

let check { unit; _ } v =
  if not (is_date v || Num.is_number v) then refuse 5733201 "Densify field type must be numeric or a date";
  if is_date v <> (unit <> None) then refuse 6053600 "Dates are densified with a unit, and numbers without"

let rec is_prefix a b = match (a, b) with x :: a, y :: b -> x = y && is_prefix a b | [], _ -> true | _ -> false

(* What a partition has reached: the next value that must not be missing, and what its new documents have beside it. *)
type partition = { mutable next : Bson.t; base : Bson.t }

let most = 500_000

let densify spec : Flow.stage =
  let o = read "$densify" [ "field"; "partitionByFields"; "range" ] spec ~wrong:9 in
  let field = need path o "field" in
  let range = range_of (need document o "range") in
  let by =
    List.map
      (function Bson.String name -> (name, Path.names name) | _ -> refuse 14 "$densify: 'partitionByFields' must be strings")
      (Option.value ~default:[] (list o "partitionByFields"))
  in
  if range.bounds = Partition && by = [] then refuse 5733408 "One cannot specify the bounds as 'partition' without specifying a non-empty array of partitionByFields";
  let check_name (name, names) =
    if is_prefix field names then refuse 8993000 "partitionByFields '%s' cannot include the field that is being densified" name;
    if is_prefix names field then refuse 9554500 "the field that is being densified cannot include partitionByFields '%s'" name
  in
  List.iter check_name by;
  let name = String.concat "." field in
  let sorter = Sorter.compile (Document (List.map (fun name -> (name, Bson.Int 1)) ((if range.bounds = Full then [] else List.map fst by) @ [ name ]))) in
  let value doc = Option.value ~default:Bson.Null (Path.get doc name) in
  let base doc = List.fold_left (fun base (name, names) -> Option.fold ~none:base ~some:(fun v -> Path.put names v base) (Path.get doc name)) (Bson.Document []) by in
  let between docs =
    let docs = Sorter.sort sorter docs in
    let partitions = Table.create 16 and in_order = ref [] and made = ref 0 in
    let start base next =
      let p = { base; next } in
      Table.add partitions base p;
      in_order := p :: !in_order;
      p
    in
    (* the documents of a partition that are still missing up to [bound] *)
    let rec missing p bound () =
      if not (bound p.next) then Seq.Nil
      else begin
        incr made;
        if !made > most then refuse 5897900 "Generated %d documents in $densify, which is over the limit of %d" !made most;
        let doc = Path.put field p.next p.base in
        p.next <- after range p.next;
        Seq.Cons (doc, missing p bound)
      end
    in
    let least = lazy (List.find (fun doc -> value doc <> Bson.Null) docs |> value) in
    let first v = match range.bounds with Full -> Lazy.force least | Partition -> v | Between (low, _) -> low in
    let is_below bound v = Bson.compare v bound < 0 in
    let inside = match range.bounds with Between (_, high) -> is_below high | _ -> Fun.const true in
    let one doc =
      match value doc with
      | Null -> Seq.return doc
      | v ->
        check range v;
        let base = base doc in
        let is_first = not (Table.mem partitions base) in
        let p = if is_first then start base (first v) else Table.find partitions base in
        (* MongoDB gives the first document of a partition before what is missing if it is no more than a step away from it. *)
        let is_near = is_first && range.bounds = Full && Bson.compare v (after range p.next) <= 0 in
        let and_itself () =
          if Bson.compare p.next v = 0 then p.next <- after range v;
          Seq.Cons (doc, Seq.empty)
        in
        Seq.append (if is_near then Seq.empty else missing p (fun next -> is_below v next && inside next)) and_itself
    in
    let rest () =
      let bound =
        match range.bounds with
        | Partition -> Fun.const false
        | Between (_, high) -> is_below high
        | Full -> (match List.rev docs with [] -> Fun.const false | last :: _ -> let greatest = value last in fun v -> Bson.compare v greatest <= 0)
      in
      (match range.bounds with Between (low, _) when by = [] && !in_order = [] -> ignore (start (Bson.Document []) low) | _ -> ());
      Seq.concat_map (fun p -> missing p bound) (List.to_seq (List.rev !in_order)) ()
    in
    Seq.append (Seq.concat_map one (List.to_seq docs)) rest
  in
  Flow.gather (fun () ->
      let docs = ref [] in
      { add = (fun doc -> docs := doc :: !docs); result = (fun () -> between (List.rev !docs)) })
